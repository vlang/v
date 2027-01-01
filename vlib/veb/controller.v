module veb

import net.urllib

type ControllerHandler = fn (ctx &Context, mut url urllib.URL, host string) &Context

pub struct ControllerPath {
pub:
	path    string
	handler ControllerHandler = unsafe { nil }
pub mut:
	host string
mut:
	// Retain metadata when the concrete controller type is erased by its handler.
	documented_routes []RouteInfo
}

interface ControllerInterface {
	controllers        []&ControllerPath
	openapi_tag_groups []OpenApiTagGroup
}

pub struct Controller {
pub mut:
	controllers        []&ControllerPath
	openapi_tag_groups []OpenApiTagGroup
}

// register_controller mounts a controller at a path segment boundary.
// A mount at `/admin` handles `/admin` and `/admin/foo` but leaves `/administrator`
// available to the main app.
pub fn (mut c Controller) register_controller[A, X](path string, mut global_app A) ! {
	c.controllers << controller[A, X](path, mut global_app)!
}

// register_openapi_tag_group registers a parent tag declaration for automatic OpenAPI collection.
pub fn (mut c Controller) register_openapi_tag_group(group OpenApiTagGroup) {
	c.openapi_tag_groups << group
}

// controller generates a new Controller for the main app
pub fn controller[A, X](path string, mut global_app A) !&ControllerPath {
	routes := generate_routes[A, X](global_app)!
	controllers_sorted := check_duplicate_routes_in_controllers[A](global_app, routes)!

	// Route metadata is only needed for `route_info` and runtime OpenAPI generation.
	// Applications serving a pre-generated OpenAPI document can pass
	// `-d veb_skip_route_metadata` to skip `flatten_route_info` monomorphization
	// for every controller. Dispatch, middleware, and route matching are unaffected.
	mut documented_routes := []RouteInfo{}
	$if !veb_skip_route_metadata ? {
		documented_routes = flatten_route_info[A](global_app, routes)
	}

	// generate struct with closure so the generic type is encapsulated in the closure
	// no need to type `ControllerHandler` as generic since it's not needed for closures
	return &ControllerPath{
		path:              path
		documented_routes: documented_routes
		handler:           fn [mut global_app, path, routes, controllers_sorted] [A, X](ctx &Context, mut url urllib.URL, host string) &Context {
			strip_controller_prefix(mut url, path)
			// Nested controllers and the user context below read the mount from the
			// request's base context, which is mutated here like after the dispatch.
			mut ctx_mut := unsafe { &Context(ctx) }
			if ctx_mut.controller_mount_path == '' {
				ctx_mut.controller_mount_path = path
			} else {
				ctx_mut.controller_mount_path += path
			}

			// match controller paths
			$if A is ControllerInterface {
				if completed_context := handle_controllers[X](controllers_sorted, ctx, mut url,
					host)
				{
					return completed_context
				}
			}

			// create a new user context and pass the veb's context
			mut user_context := X{}
			user_context.Context = ctx

			handle_route[A, X](mut global_app, mut user_context, url, host, &routes)
			// Preserve the handled context on the heap before the stack-local user context goes away.
			ctx_mut.preserve_for_response_writer(mut user_context.Context)
			return ctx
		}
	}
}

// register_host_controller mounts a controller for a host and path. Matching
// host controllers take priority over general controllers, longest path first.
pub fn (mut c Controller) register_host_controller[A, X](host string, path string, mut global_app A) ! {
	c.controllers << controller_host[A, X](host, path, mut global_app)!
}

// controller_host generates a controller which only handles incoming requests from the `host` domain
pub fn controller_host[A, X](host string, path string, mut global_app A) !&ControllerPath {
	mut ctrl := controller[A, X](path, mut global_app)!
	ctrl.host = normalize_route_host(host)
	return ctrl
}

fn matches_controller_path(path string, prefix string) bool {
	return path.starts_with(prefix) && (path.len == prefix.len || prefix.ends_with('/')
		|| path[prefix.len] == `/`)
}

// Only literal slashes can separate the segments of a mount.
fn matches_controller_url(url &urllib.URL, prefix string) bool {
	if !matches_controller_path(url.path, prefix) {
		return false
	}
	if !url.raw_path.contains('%2F') && !url.raw_path.contains('%2f') {
		return true
	}
	escaped := url.escaped_path()
	mut offset := 0
	for ch in prefix {
		if ch == `/` && escaped[offset] != `/` {
			return false
		}
		offset += if escaped[offset] == `%` { 3 } else { 1 }
	}
	return prefix.ends_with('/') || offset == escaped.len || escaped[offset] == `/`
}

fn check_duplicate_routes_in_controllers[T](global_app &T, routes map[string]Route) ![]&ControllerPath {
	mut controllers_sorted := []&ControllerPath{}
	$if T is ControllerInterface {
		mut paths := []string{}
		controllers_sorted = global_app.controllers.filter(it.host != '')
		controllers_sorted.sort(a.path.len > b.path.len)
		mut general := global_app.controllers.filter(it.host == '')
		general.sort(a.path.len > b.path.len)
		controllers_sorted << general
		for controller in general {
			if controller.path in paths {
				return error('conflicting paths: duplicate controller handling the route "${controller.path}"')
			}
			paths << controller.path
		}
		for method_name, route in routes {
			for controller_path in paths {
				if matches_controller_path(route.path, controller_path) {
					return error('conflicting paths: method "${method_name}" with route "${route.path}" should be handled by the Controller of path "${controller_path}"')
				}
			}
		}
	}
	return controllers_sorted
}

fn handle_controllers[X](controllers []&ControllerPath, ctx &Context, mut url urllib.URL, host string) ?&Context {
	for controller in controllers {
		// skip controller if the hosts don't match
		if controller.host != '' && host != controller.host {
			continue
		}
		if matches_controller_url(url, controller.path) {
			// pass route handling to the controller
			return controller.handler(ctx, mut url, host)
		}
	}

	return none
}

// Controller prefixes are matched against the decoded path. Count each escape
// as one byte, then root the suffix before decoding any leading escaped slash.
fn strip_controller_prefix(mut url urllib.URL, path string) {
	if url.raw_path != '' {
		escaped := url.escaped_path()
		mut end := 0
		for _ in 0 .. path.len {
			end += if escaped[end] == `%` { 3 } else { 1 }
		}
		suffix := escaped[end..]
		rooted := if suffix.starts_with('/') { suffix } else { '/' + suffix }
		url.set_path(rooted) or { return }
		return
	}
	suffix := url.path.all_after_first(path)
	url.path = if suffix.starts_with('/') { suffix } else { '/' + suffix }
}
