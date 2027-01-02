module veb

import net.urllib

@[heap]
struct ControllerBoundaryTracker {
mut:
	hit string
}

fn boundary_handler(mut tracker &ControllerBoundaryTracker) ControllerHandler {
	return fn [mut tracker] (ctx &Context, mut url urllib.URL, host string) &Context {
		tracker.hit = url.path
		return ctx
	}
}

// controller_boundary_dispatch returns the path seen by the controller handler
// when the controller matched, or an empty string when it did not.
fn controller_boundary_dispatch(ctrl_path string, request_path string, mut tracker &ControllerBoundaryTracker) !string {
	tracker.hit = ''
	ctrl := &ControllerPath{
		path:    ctrl_path
		handler: boundary_handler(mut tracker)
	}
	mut url := urllib.parse(request_path)!
	ctx := &Context{}
	if _ := handle_controllers[Context]([ctrl], ctx, mut url, '') {
		return tracker.hit
	}
	return ''
}

fn test_controller_paths_require_a_path_boundary() {
	mut tracker := &ControllerBoundaryTracker{}
	for path in ['/admin', '/admin/', '/admin/users', '/admin/a/b'] {
		assert controller_boundary_dispatch('/admin', path, mut tracker)! == path
	}
	for path in ['/admin/users', '/admin/', '/admin/a/b'] {
		assert controller_boundary_dispatch('/admin/', path, mut tracker)! == path
	}
	assert controller_boundary_dispatch('/', '/anything', mut tracker)! == '/anything'

	for case in [['/admin', '/adminX'], ['/admin', '/administrator'],
		['/admin', '/administrator/panel'], ['/admin/', '/admin'], ['/api', '/apiv2']] {
		hit := controller_boundary_dispatch(case[0], case[1], mut tracker)!
		assert hit == '', 'controller "${case[0]}" matched "${case[1]}" (rewritten to "${hit}")'
	}
}
