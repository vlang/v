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
	// a route.
	assert shared_dispatch_request(.post, '/fixed', 'example.test').res.status_code == 405
	assert shared_dispatch_request(.get, '/fixed?block=1', 'example.test').res.body == 'blocked-before'
}

// A wrong method returns 405 with an Allow header.
struct MethodApp {}

struct MethodContext {
	Context
}

fn (app &MethodApp) index(mut ctx MethodContext) Result {
	return ctx.text('index')
}

@['/'; post]
fn (app &MethodApp) root_post(mut ctx MethodContext) Result {
	return ctx.text('root post')
}

@['/only-get']
fn (app &MethodApp) only_get(mut ctx MethodContext) Result {
	return ctx.text('got it')
}

@['/two-verbs'; get; delete]
fn (app &MethodApp) two_verbs(mut ctx MethodContext) Result {
	return ctx.text('either is fine')
}

@['/param/:id'; put]
fn (app &MethodApp) param_put(mut ctx MethodContext, id int) Result {
	return ctx.text('put ${id}')
}

@['/param/:item'; post]
fn (app &MethodApp) param_post(mut ctx MethodContext, item int) Result {
	return ctx.text('post ${item}')
}

@['/same'; get; delete]
fn (app &MethodApp) same_get(mut ctx MethodContext) Result {
	return ctx.text('same get')
}

@['/same'; post; delete]
fn (app &MethodApp) same_post(mut ctx MethodContext) Result {
	return ctx.text('same post')
}

@['/host-only'; get; host: 'example.test']
fn (app &MethodApp) host_get(mut ctx MethodContext) Result {
	return ctx.text('host get')
}

@['/host-only'; post; host: 'example.test']
fn (app &MethodApp) host_post(mut ctx MethodContext) Result {
	return ctx.text('host post')
}

@['/host-only'; put; host: 'other.test']
fn (app &MethodApp) other_host_put(mut ctx MethodContext) Result {
	return ctx.text('other host put')
}

// method_request renders one method and URL through the dispatcher.
fn method_request(method http.Method, url string) &Context {
	return method_host_request(method, url, 'localhost')
}

fn method_host_request(method http.Method, url string, host string) &Context {
	mut app := MethodApp{}
	return render_request[MethodApp, MethodContext](mut app, http.Request{
		method: method
		url:    url
		header: http.new_header_from_map({
			.host: host
		})
	}) or { panic(err) }
}

fn test_a_matching_method_still_answers_200() {
	ctx := method_request(.get, '/only-get')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'got it'
}

fn test_a_wrong_method_answers_405() {
	// The behaviour change itself: this was `404 Not Found`.
	ctx := method_request(.post, '/only-get')
	assert ctx.res.status_code == int(http.Status.method_not_allowed)
}

fn test_a_405_carries_an_allow_header_naming_the_accepted_methods() {
	ctx := method_request(.post, '/only-get')
	assert ctx.res.header.get_custom('Allow') or { '' } == 'GET'
}

fn test_405_lists_every_method_a_multi_verb_route_accepts() {
	ctx := method_request(.patch, '/two-verbs')
	assert ctx.res.status_code == int(http.Status.method_not_allowed)
	assert ctx.res.header.get_custom('Allow') or { '' } == 'GET,DELETE'
}

fn test_a_parameterised_route_also_reports_405() {
	// A parameterised route must not be mistaken for an unknown path; the client
	// asked for /param/1 with the wrong verb, not for a path that does not exist.
	ctx := method_request(.post, '/param/1')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'post 1'
	wrong_method := method_request(.patch, '/param/1')
	assert wrong_method.res.status_code == int(http.Status.method_not_allowed)
	assert wrong_method.res.header.get_custom('Allow') or { '' } == 'PUT,POST'
}

fn test_405_combines_separate_handlers_and_deduplicates_methods() {
	ctx := method_request(.put, '/same')
	assert ctx.res.status_code == int(http.Status.method_not_allowed)
	assert ctx.res.header.get_custom('Allow') or { '' } == 'GET,DELETE,POST'
	assert method_request(.get, '/same').res.body == 'same get'
	assert method_request(.post, '/same').res.body == 'same post'
}

fn test_405_combines_root_handlers_and_the_index_alias() {
	root := method_request(.put, '/')
	assert root.res.status_code == int(http.Status.method_not_allowed)
	assert root.res.header.get_custom('Allow') or { '' } == 'GET,POST'
	ctx := method_request(.put, '/index')
	assert ctx.res.status_code == int(http.Status.method_not_allowed)
	assert ctx.res.header.get_custom('Allow') or { '' } == 'GET'
	// Empty paths can reach the selector, but are not valid HTTP request URIs.
	app := MethodApp{}
	routes := generate_routes[MethodApp, MethodContext](&app) or { panic(err) }
	selected := select_route_ignoring_method(&routes, '', 'localhost') or { panic('missing route') }
	assert allowed_methods_for_route(&routes, selected, '', 'localhost') == [
		http.Method.get,
		.post,
	]
}

fn test_405_combines_only_handlers_for_the_request_host() {
	ctx := method_host_request(.delete, '/host-only', 'example.test')
	assert ctx.res.status_code == int(http.Status.method_not_allowed)
	assert ctx.res.header.get_custom('Allow') or { '' } == 'GET,POST'
	other := method_host_request(.delete, '/host-only', 'other.test')
	assert other.res.status_code == int(http.Status.method_not_allowed)
	assert other.res.header.get_custom('Allow') or { '' } == 'PUT'
	unknown := method_host_request(.delete, '/host-only', 'unknown.test')
	assert unknown.res.status_code == int(http.Status.not_found)
	assert unknown.res.header.get_custom('Allow') or { '' } == ''
}

fn test_405_keeps_first_matching_resource_and_host_fallbacks() {
	mut routes := map[string]Route{}
	insert_route_metadata(mut routes, 'parameter', ['/items/:id', 'get', 'host: example.test'], [], [], unsafe { nil }) or { panic(err) }
	insert_route_metadata(mut routes, 'literal', ['/items/fixed', 'put'], [], [], unsafe { nil }) or { panic(err) }
	insert_route_metadata(mut routes, 'other_parameter', ['/items/:name', 'post', 'host: example.test'], [], [], unsafe { nil }) or { panic(err) }
	insert_route_metadata(mut routes, 'fallback', ['/items/:value', 'delete'], [], [], unsafe { nil }) or { panic(err) }
	selected := select_route_ignoring_method(&routes, '/items/fixed', 'example.test') or { panic('missing route') }
	assert selected.name == 'parameter'
	assert allowed_methods_for_route(&routes, selected, '/items/fixed', 'example.test') == [
		http.Method.get,
		.post,
		.delete,
	]
	other := select_route_ignoring_method(&routes, '/items/fixed', 'other.test') or { panic('missing route') }
	assert other.name == 'literal'
	assert allowed_methods_for_route(&routes, other, '/items/fixed', 'other.test') == [http.Method.put]
}

fn test_405_keeps_variadic_specificity_and_non_variadic_precedence() {
	mut routes := map[string]Route{}
	insert_route_metadata(mut routes, 'catch_all', ['/:path...', 'delete'], [], [], unsafe { nil }) or { panic(err) }
	insert_route_metadata(mut routes, 'api', ['/api/:path...', 'get'], [], [], unsafe { nil }) or { panic(err) }
	insert_route_metadata(mut routes, 'api_post', ['/api/:other...', 'post'], [], [], unsafe { nil }) or { panic(err) }
	insert_route_metadata(mut routes, 'item', ['/api/items/:id', 'patch'], [], [], unsafe { nil }) or { panic(err) }
	selected := select_route_ignoring_method(&routes, '/api/other/path', '') or { panic('missing route') }
	assert selected.name == 'api'
	assert allowed_methods_for_route(&routes, selected, '/api/other/path', '') == [
		http.Method.get,
		.post,
	]
	item := select_route_ignoring_method(&routes, '/api/items/1', '') or { panic('missing route') }
	assert item.name == 'item'
	assert allowed_methods_for_route(&routes, item, '/api/items/1', '') == [http.Method.patch]
}

fn test_an_unknown_path_is_still_a_404() {
	// The companion assertion: fixing 405 must not swallow 404. An unknown path
	// must not answer 405, because no route claimed it.
	ctx := method_request(.get, '/no-such-route')
	assert ctx.res.status_code == int(http.Status.not_found)
	assert ctx.res.header.get_custom('Allow') or { '' } == ''
}

// Build URLs from handler names.
//
// Every redirect, every link in a template and every `Location` header is a
// route path written by hand somewhere else than the route, and renames rot
// them silently. `url_for` reads the same attributes the router reads, so the
// name and the parameters are checked where they are used. It is pure — no
// server, no request — which is what makes it fully testable here.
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
