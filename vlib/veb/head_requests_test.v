module veb

import net.http

// HEAD is GET without a payload (RFC 9110 section 9.1): a HEAD request must
// reach the GET route for the same resource, run the same middleware, and
// answer with the headers a GET would send. These tests drive the real
// dispatcher through render_request-free `handle_request_and_route`, like the
// other dispatch tests in this package.
struct HeadApp {
	Middleware[HeadContext]
}

struct HeadContext {
	Context
}

fn (app &HeadApp) index(mut ctx HeadContext) Result {
	return ctx.text('hello')
}

@['/items/:id'; get]
fn (app &HeadApp) item(mut ctx HeadContext, id int) Result {
	return ctx.text('item ${id}')
}

@['/greet'; get]
fn (app &HeadApp) greet(mut ctx HeadContext, name string) Result {
	return ctx.text('hi ${name}')
}

@['/submit'; post]
fn (app &HeadApp) submit(mut ctx HeadContext) Result {
	return ctx.text('submitted')
}

@['/explicit'; get]
fn (app &HeadApp) explicit_get(mut ctx HeadContext) Result {
	ctx.res.header.add_custom('X-Handler', 'get') or {}
	return ctx.text('get body')
}

@['/explicit'; head]
fn (app &HeadApp) explicit_head(mut ctx HeadContext) Result {
	ctx.res.header.add_custom('X-Handler', 'head') or {}
	return ctx.text('head body')
}

@['/guarded']
fn (app &HeadApp) guarded(mut ctx HeadContext) Result {
	ctx.res.header.add_custom('X-Handler', 'guarded') or {}
	return ctx.text('guarded')
}

@['/unguarded']
fn (app &HeadApp) unguarded(mut ctx HeadContext) Result {
	return ctx.text('unguarded')
}

fn head_request(method http.Method, url string) &Context {
	mut app := HeadApp{}
	app.route_use('/guarded',
		handler: fn (mut ctx HeadContext) bool {
			ctx.res.header.add_custom('X-Guarded', 'before') or {}
			return true
		}
		methods: [.get]
	)
	app.route_use('/guarded',
		after:   true
		handler: fn (mut ctx HeadContext) bool {
			ctx.res.header.add_custom('X-Guarded-After', 'after') or {}
			return true
		}
		methods: [.get]
	)
	routes := generate_routes[HeadApp, HeadContext](&app) or { panic(err) }
	return handle_request_and_route[HeadApp, HeadContext](mut app, http.Request{
		method: method
		url:    url
		header: http.new_header_from_map({
			http.CommonHeader.host: 'localhost'
		})
	}, 0, RequestParams{
		routes: &routes
	})
}

fn test_head_to_index_get_route_answers_200_with_length_and_no_body() {
	ctx := head_request(.head, '/')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == ''
	assert ctx.res.header.get(.content_length) or { '' } == 'hello'.len.str()
	// The GET request still carries its payload.
	get := head_request(.get, '/')
	assert get.res.status_code == int(http.Status.ok)
	assert get.res.body == 'hello'
}

fn test_head_reaches_the_implicit_index_alias() {
	ctx := head_request(.head, '/index')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == ''
	assert ctx.res.header.get(.content_length) or { '' } == 'hello'.len.str()
}

fn test_head_to_parameterised_get_route_uses_path_parameters() {
	ctx := head_request(.head, '/items/42')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == ''
	assert ctx.res.header.get(.content_length) or { '' } == 'item 42'.len.str()
}

fn test_head_to_get_route_binds_parameters_from_query() {
	ctx := head_request(.head, '/greet?name=Ada')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == ''
	assert ctx.res.header.get(.content_length) or { '' } == 'hi Ada'.len.str()
}

fn test_explicit_head_route_wins_over_the_get_fallback() {
	get := head_request(.get, '/explicit')
	assert get.res.header.get_custom('X-Handler') or { '' } == 'get'
	assert get.res.body == 'get body'
	head := head_request(.head, '/explicit')
	assert head.res.status_code == int(http.Status.ok)
	assert head.res.body == ''
	assert head.res.header.get_custom('X-Handler') or { '' } == 'head'
	assert head.res.header.get(.content_length) or { '' } == 'head body'.len.str()
}

fn test_head_does_not_fall_back_to_post_routes() {
	ctx := head_request(.head, '/submit')
	assert ctx.res.status_code == int(http.Status.method_not_allowed)
	assert ctx.res.header.get_custom('Allow') or { '' } == 'POST'
}

fn test_head_to_unknown_path_is_404() {
	ctx := head_request(.head, '/no-such-route')
	assert ctx.res.status_code == int(http.Status.not_found)
	assert ctx.res.header.get_custom('Allow') or { '' } == ''
}

fn test_405_allow_header_lists_head_for_get_routes() {
	ctx := head_request(.put, '/')
	assert ctx.res.status_code == int(http.Status.method_not_allowed)
	assert ctx.res.header.get_custom('Allow') or { '' } == 'GET,HEAD'
	// Explicitly declaring both verbs does not list HEAD twice.
	explicit := head_request(.post, '/explicit')
	assert explicit.res.status_code == int(http.Status.method_not_allowed)
	assert explicit.res.header.get_custom('Allow') or { '' } == 'GET,HEAD'
	// A GET-only parameterised resource advertises HEAD too.
	items := head_request(.post, '/items/7')
	assert items.res.status_code == int(http.Status.method_not_allowed)
	assert items.res.header.get_custom('Allow') or { '' } == 'GET,HEAD'
}

fn test_head_runs_get_route_middleware() {
	ctx := head_request(.head, '/guarded')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == ''
	assert ctx.res.header.get_custom('X-Handler') or { '' } == 'guarded'
	// GET-only route middleware must not be skipped on HEAD, or it would be a
	// way around auth and logging.
	assert ctx.res.header.get_custom('X-Guarded') or { '' } == 'before'
	assert ctx.res.header.get_custom('X-Guarded-After') or { '' } == 'after'
	plain := head_request(.head, '/unguarded')
	assert plain.res.status_code == int(http.Status.ok)
	assert plain.res.header.get_custom('X-Guarded') or { '' } == ''
}
