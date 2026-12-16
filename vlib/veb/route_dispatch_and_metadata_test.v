module veb

import net.http
import net.urllib

struct MetadataContext {
	Context
}

struct MetadataApp {
	Middleware[MetadataContext]
}

@['/items/:id'; get; delete; host: 'example.test']
fn (app &MetadataApp) item(mut ctx MetadataContext, id int) Result {
	return ctx.text(id.str())
}

@['/search'; get; post]
fn (app &MetadataApp) search(mut ctx MetadataContext, query string, page int) Result {
	return ctx.text('${query}:${page}')
}

@['/health'; get]
fn (app &MetadataApp) health(mut ctx MetadataContext) Result {
	return ctx.text('ok')
}

fn test_shared_route_metadata_keeps_arguments_hosts_and_middleware() {
	mut app := MetadataApp{}
	app.route_use('/items/:id', handler: fn (mut ctx MetadataContext) bool { return true })
	app.route_use('/search',
		after:   true
		handler: fn (mut ctx MetadataContext) bool { return true }
	)
	routes := generate_routes[MetadataApp, MetadataContext](app)!
	assert routes.len == 3
	item := routes['item'] or { panic('missing item route') }
	assert item.path == '/items/:id'
	assert item.words == ['items', ':id']
	assert item.methods == [http.Method.get, .delete]
	assert item.host == 'example.test'
	assert item.parameter_names == ['id']
	assert item.middlewares.len == 1
	assert item.after_middlewares.len == 0
	search := routes['search'] or { panic('missing search route') }
	assert search.parameter_names == ['query', 'page']
	assert search.middlewares.len == 0
	assert search.after_middlewares.len == 1
	health := routes['health'] or { panic('missing health route') }
	assert health.parameter_names.len == 0
	assert health.words == ['health']
}

fn test_controller_metadata_flag_preserves_dispatch_and_middleware() {
	mut app := MetadataApp{}
	app.route_use('/items/:id',
		handler: fn (mut ctx MetadataContext) bool {
			ctx.res.header.set_custom('X-Metadata-Test', 'visited') or { panic(err) }
			return true
		}
	)
	ctrl := controller[MetadataApp, MetadataContext]('/api', mut app)!
	$if veb_skip_route_metadata ? {
		assert ctrl.documented_routes.len == 0
	} $else {
		assert ctrl.documented_routes.any(it.path == '/items/:id')
	}
	mut url := urllib.parse_request_uri('/api/items/7')!
	ctx := &Context{
		req: http.Request{
			method: .get
			url:    '/api/items/7'
		}
	}
	completed := ctrl.handler(ctx, mut url, 'example.test')
	assert completed.res.body == '7'
	header_value := completed.res.header.get_custom('X-Metadata-Test') or { '' }
	assert header_value == 'visited'
}

struct SharedDispatchContext {
	Context
}

@[heap]
struct SharedDispatchApp {
	Middleware[SharedDispatchContext]
}

@['/:path...'; get]
fn (mut app SharedDispatchApp) fallback(mut ctx SharedDispatchContext, path string) Result {
	return ctx.text('fallback:${path}')
}

@['/api/:path...'; get]
fn (mut app SharedDispatchApp) api_fallback(mut ctx SharedDispatchContext, path string) Result {
	return ctx.text('api:${path}')
}

@['/api/items/:id'; get; delete]
fn (mut app SharedDispatchApp) item(mut ctx SharedDispatchContext, id int) Result {
	return ctx.text('item:${id}')
}

@['/fixed'; get; host: 'example.test']
fn (mut app SharedDispatchApp) fixed(mut ctx SharedDispatchContext) Result {
	return ctx.text('fixed')
}

fn shared_dispatch_request(method http.Method, path string, host string) &Context {
	mut app := &SharedDispatchApp{}
	app.route_use('/fixed',
		handler: fn (mut ctx SharedDispatchContext) bool {
			if ctx.query['block'] == '1' {
				ctx.text('blocked-before')
				return false
			}
			ctx.req.header.add_custom('X-Before', 'yes') or { panic(err) }
			return true
		}
	)
	app.use(
		after:   true
		handler: fn (mut ctx SharedDispatchContext) bool {
			ctx.res.body += ':global-after'
			return true
		}
	)
	app.route_use('/fixed',
		after:   true
		handler: fn (mut ctx SharedDispatchContext) bool {
			assert ctx.req.header.get_custom('X-Before') or { '' } == 'yes'
			ctx.res.body += ':route-after'
			return true
		}
	)
	routes := generate_routes[SharedDispatchApp, SharedDispatchContext](app) or { panic(err) }
	return handle_request_and_route[SharedDispatchApp, SharedDispatchContext](mut app,
		http.Request{
			method: method
			url:    path
			header: http.new_header_from_map({
				http.CommonHeader.host: host
			})
		}, 0, RequestParams{ routes: &routes })
}

fn test_shared_dispatch_preserves_variadic_host_and_middleware_rules() {
	assert shared_dispatch_request(.get, '/other/path', 'example.test').res.body == 'fallback:/other/path:global-after'
	assert shared_dispatch_request(.get, '/api/other/path', 'example.test').res.body == 'api:other/path:global-after'
	assert shared_dispatch_request(.get, '/api/items/42', 'example.test').res.body == 'item:42:global-after'
	assert shared_dispatch_request(.delete, '/api/items/43', 'example.test').res.body == 'item:43:global-after'
	assert shared_dispatch_request(.get, '/fixed', 'example.test').res.body == 'fixed:global-after:route-after'
	assert shared_dispatch_request(.get, '/fixed', 'other.test').res.body == 'fallback:/fixed:global-after'
	// /fixed is registered for `get` on example.test, so a POST is still not
	// handled. It is now a 405 rather than a 404, because the path does belong to
	// a route - see method_not_allowed_test.v for that behaviour on its own.
	assert shared_dispatch_request(.post, '/fixed', 'example.test').res.status_code == 405
	assert shared_dispatch_request(.get, '/fixed?block=1', 'example.test').res.body == 'blocked-before'
}
