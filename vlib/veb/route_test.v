module veb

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
