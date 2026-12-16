// Build URLs from handler names.
//
// Every redirect, every link in a template and every `Location` header is a
// route path written by hand somewhere else than the route, and renames rot
// them silently. `url_for` reads the same attributes the router reads, so the
// name and the parameters are checked where they are used. It is pure — no
// server, no request — which is what makes it fully testable here.
module veb

import net.urllib

struct UrlApp {}

struct UrlContext {
	Context
}

@['/']
fn (app &UrlApp) index(mut ctx UrlContext) Result {
	return ctx.text('home')
}

@['/user/:id']
fn (app &UrlApp) user(mut ctx UrlContext, id int) Result {
	return ctx.text('user ${id}')
}

@['/items/:category/:id']
fn (app &UrlApp) item(mut ctx UrlContext, category string, id int) Result {
	return ctx.text('${category}/${id}')
}

@['/files/:path...']
fn (app &UrlApp) files(mut ctx UrlContext, path string) Result {
	return ctx.text(path)
}

fn (app &UrlApp) auto_mapped(mut ctx UrlContext) Result {
	return ctx.text('auto')
}

// cache_key is an app helper, not a handler: it returns `string`, so the
// dispatcher never registers a route for it and `url_for` must not either.
fn (app &UrlApp) cache_key() string {
	return 'k'
}

fn test_url_for_builds_a_static_route() {
	assert url_for[UrlApp]('index') or { '' } == '/'
}

fn test_url_for_substitutes_one_parameter() {
	assert url_for[UrlApp]('user', '42') or { '' } == '/user/42'
}

fn test_url_for_substitutes_parameters_in_route_order() {
	assert url_for[UrlApp]('item', 'books', '7') or { '' } == '/items/books/7'
}

fn test_url_for_joins_a_variadic_tail() {
	assert url_for[UrlApp]('files', 'a/b/c') or { '' } == '/files/a/b/c'
}

fn test_url_for_resolves_an_auto_mapped_route() {
	// No attribute means `GET /<method name>`, and the builder reads the same
	// rule the router does.
	assert url_for[UrlApp]('auto_mapped') or { '' } == '/auto_mapped'
}

fn test_url_for_rejects_an_unknown_handler() {
	if _ := url_for[UrlApp]('no_such_handler') {
		assert false, 'an unknown handler must be none, not a path'
	}
}

fn test_url_for_rejects_a_missing_parameter() {
	if _ := url_for[UrlApp]('user') {
		assert false, 'a route with an unfilled parameter must be none'
	}
}

fn test_url_for_rejects_an_extra_parameter() {
	// Extra values have nowhere to go; silently dropping them would hide a
	// caller that drifted from the route.
	if _ := url_for[UrlApp]('user', '42', 'spare') {
		assert false, 'surplus parameters must be none, not a longer path'
	}
}

fn test_url_for_escapes_reserved_characters_in_a_segment() {
	assert url_for[UrlApp]('user', 'a?b') or { '' } == '/user/a%3Fb'
	assert url_for[UrlApp]('user', 'a#b') or { '' } == '/user/a%23b'
	assert url_for[UrlApp]('user', 'a b') or { '' } == '/user/a%20b'
	assert url_for[UrlApp]('user', 'a/b') or { '' } == '/user/a%2Fb'
}

fn test_url_for_round_trips_reserved_characters() {
	for value in ['a?b', 'a#b', 'a b', 'a/b', 'a%20b'] {
		built := url_for[UrlApp]('user', value) or { '' }
		segment := built.all_after_last('/')
		assert urllib.path_unescape(segment)! == value
	}
}

fn test_url_for_escapes_each_variadic_component() {
	// Separators stay `/`; reserved characters inside a component are escaped.
	assert url_for[UrlApp]('files', 'a?b/c#d') or { '' } == '/files/a%3Fb/c%23d'
	assert url_for[UrlApp]('files', 'a b', 'c/d') or { '' } == '/files/a%20b/c/d'
}

fn test_url_for_rejects_a_non_handler_helper() {
	// `cache_key` returns `string`, so the dispatcher has no such route.
	if _ := url_for[UrlApp]('cache_key') {
		assert false, 'a non-handler helper must be none, not a path'
	}
}

struct RoutePair {
	url   string
	route string
}

fn (rp RoutePair) test() ?[]string {
	url := rp.url.split('/').filter(it != '')
	route := rp.route.split('/').filter(it != '')
	return route_matches(url, route)
}

fn (rp RoutePair) test_match() {
	rp.test() or { panic('should match: ${rp}') }
}

fn (rp RoutePair) test_no_match() {
	rp.test() or { return }
	panic('should not match: ${rp}')
}

fn (rp RoutePair) test_param(expected []string) {
	res := rp.test() or { panic('should match: ${rp}') }
	assert res == expected
}

fn test_route_no_match() {
	tests := [
		RoutePair{
			url:   '/a'
			route: '/a/b/c'
		},
		RoutePair{
			url:   '/a/'
			route: '/a/b/c'
		},
		RoutePair{
			url:   '/a/b'
			route: '/a/b/c'
		},
		RoutePair{
			url:   '/a/b/'
			route: '/a/b/c'
		},
		RoutePair{
			url:   '/a/c/b'
			route: '/a/b/c'
		},
		RoutePair{
			url:   '/a/c/b/'
			route: '/a/b/c'
		},
		RoutePair{
			url:   '/a/b/c/d'
			route: '/a/b/c'
		},
		RoutePair{
			url:   '/a/b/c'
			route: '/'
		},
	]
	for test in tests {
		test.test_no_match()
	}
}

fn test_route_exact_match() {
	tests := [
		RoutePair{
			url:   '/a/b/c'
			route: '/a/b/c'
		},
		RoutePair{
			url:   '/a/b/c/'
			route: '/a/b/c'
		},
		RoutePair{
			url:   '/a'
			route: '/a'
		},
		RoutePair{
			url:   '/'
			route: '/'
		},
	]
	for test in tests {
		test.test_match()
	}
}

fn test_route_params_match() {
	RoutePair{
		url:   '/a/b/c'
		route: '/:a/b/c'
	}.test_match()

	RoutePair{
		url:   '/a/b/c'
		route: '/a/:b/c'
	}.test_match()

	RoutePair{
		url:   '/a/b/c'
		route: '/a/b/:c'
	}.test_match()

	RoutePair{
		url:   '/a/b/c'
		route: '/:a/b/:c'
	}.test_match()

	RoutePair{
		url:   '/a/b/c'
		route: '/:a/:b/:c'
	}.test_match()

	RoutePair{
		url:   '/one/two/three'
		route: '/:a/:b/:c'
	}.test_match()

	RoutePair{
		url:   '/one/b/c'
		route: '/:a/b/c'
	}.test_match()

	RoutePair{
		url:   '/one/two/three'
		route: '/:a/b/c'
	}.test_no_match()

	RoutePair{
		url:   '/one/two/three'
		route: '/:a/:b/c'
	}.test_no_match()

	RoutePair{
		url:   '/one/two/three'
		route: '/:a/b/:c'
	}.test_no_match()

	RoutePair{
		url:   '/a/b/c/d'
		route: '/:a/:b/:c'
	}.test_no_match()

	RoutePair{
		url:   '/1/2/3/4'
		route: '/:a/:b/:c'
	}.test_no_match()

	RoutePair{
		url:   '/a/b'
		route: '/:a/:b/:c'
	}.test_no_match()

	RoutePair{
		url:   '/1/2'
		route: '/:a/:b/:c'
	}.test_no_match()
}

fn test_route_params() {
	RoutePair{
		url:   '/a/b/c'
		route: '/:a/b/c'
	}.test_param(['a'])

	RoutePair{
		url:   '/one/b/c'
		route: '/:a/b/c'
	}.test_param(['one'])

	RoutePair{
		url:   '/one/two/c'
		route: '/:a/:b/c'
	}.test_param(['one', 'two'])

	RoutePair{
		url:   '/one/two/three'
		route: '/:a/:b/:c'
	}.test_param(['one', 'two', 'three'])

	RoutePair{
		url:   '/one/b/three'
		route: '/:a/b/:c'
	}.test_param(['one', 'three'])
}

fn test_route_params_array_match() {
	// array can only be used on the last word (TODO: add parsing / tests to ensure this)

	RoutePair{
		url:   '/a/b/c'
		route: '/a/b/:c...'
	}.test_match()

	RoutePair{
		url:   '/a/b/c/d'
		route: '/a/b/:c...'
	}.test_match()

	RoutePair{
		url:   '/a/b/c/d/e'
		route: '/a/b/:c...'
	}.test_match()

	RoutePair{
		url:   '/one/b/c/d/e'
		route: '/:a/b/:c...'
	}.test_match()

	RoutePair{
		url:   '/one/two/c/d/e'
		route: '/:a/:b/:c...'
	}.test_match()

	RoutePair{
		url:   '/one/two/three/four/five'
		route: '/:a/:b/:c...'
	}.test_match()

	RoutePair{
		url:   '/a/b'
		route: '/:a/:b/:c...'
	}.test_no_match()

	RoutePair{
		url:   '/a/b/'
		route: '/:a/:b/:c...'
	}.test_no_match()
}

fn test_route_params_array() {
	RoutePair{
		url:   '/a/b/c'
		route: '/a/b/:c...'
	}.test_param(['c'])

	RoutePair{
		url:   '/a/b/c/d'
		route: '/a/b/:c...'
	}.test_param(['c/d'])

	RoutePair{
		url:   '/a/b/c/d/'
		route: '/a/b/:c...'
	}.test_param(['c/d'])

	RoutePair{
		url:   '/a/b/c/d/e'
		route: '/a/b/:c...'
	}.test_param(['c/d/e'])

	RoutePair{
		url:   '/one/b/c/d/e'
		route: '/:a/b/:c...'
	}.test_param(['one', 'c/d/e'])

	RoutePair{
		url:   '/one/two/c/d/e'
		route: '/:a/:b/:c...'
	}.test_param(['one', 'two', 'c/d/e'])

	RoutePair{
		url:   '/one/two/three/d/e'
		route: '/:a/:b/:c...'
	}.test_param(['one', 'two', 'three/d/e'])
}

fn test_route_index_path() {
	RoutePair{
		url:   '/'
		route: '/:path...'
	}.test_param(['/'])

	RoutePair{
		url:   '/foo/bar'
		route: '/:path...'
	}.test_param(['/foo/bar'])
}

// Coverage for the free `controller_host` function. `register_host_controller`
// is already covered (vlib/veb/tests/register_host_controller_test.v), but it
// asserts only what the method appends to `Controller.controllers`. This locks
// the value `controller_host` returns: the path the inner controller was built
// with, and the host it was given, plus the fact that the handler is populated.
//
// The handler is never called, so no socket and no `not_found` resolution.
struct ChCtx {
	veb.Context
}

struct ChSubApp {}

pub fn (app &ChSubApp) index(mut ctx ChCtx) veb.Result {
	return ctx.text('sub')
}

struct ChMainApp {
	veb.Controller
}

pub fn (app &ChMainApp) index(mut ctx ChCtx) veb.Result {
	return ctx.text('main')
}

fn test_controller_host_sets_the_host_on_the_controller_it_returns() {
	mut sub := &ChSubApp{}

	ctrl := controller_host[ChSubApp, ChCtx]('example.com', '/', mut sub)!

	assert ctrl.path == '/'
	assert ctrl.host == 'example.com'
	assert !isnil(ctrl.handler)
}

fn test_controller_host_keeps_the_path_it_was_given() {
	mut sub := &ChSubApp{}

	ctrl := controller_host[ChSubApp, ChCtx]('api.example.com', '/api/v1/', mut sub)!

	assert ctrl.path == '/api/v1/'
	assert ctrl.host == 'api.example.com'
}

fn test_controller_host_returns_a_handle_that_can_be_registered() {
	mut sub := &ChSubApp{}
	mut app := &ChMainApp{}

	ctrl := controller_host[ChSubApp, ChCtx]('example.com', '/', mut sub)!
	app.controllers << ctrl

	assert app.controllers.len == 1
	assert app.controllers[0].host == 'example.com'
	assert app.controllers[0].path == '/'
}
