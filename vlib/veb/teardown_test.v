// teardown_test.v - teardown_request brackets a routed request.
//
// `render_request` reaches the same `dispatch_route` defer as every backend, and
// the panic cases need two requests in one process. The deferred ordering with a
// live transport is in `tests/teardown_deferred_test.v`.
module veb

import net.http
import os

// TeardownProbe records events through a channel: a test file has no mutable
// module state.
struct TeardownProbe {
	events chan string = chan string{cap: 64}
}

const teardown_probe = &TeardownProbe{}

fn teardown_event(event string) {
	teardown_probe.events.try_push(event)
}

fn drain_teardown_events() []string {
	mut events := []string{}
	mut event := ''
	for teardown_probe.events.try_pop(mut event) == .success {
		events << event
	}
	return events
}

struct TeardownApp {
	Middleware[TeardownContext]
	StaticHandler
}

struct TeardownContext {
	Context
mut:
	marker string
}

fn (mut ctx TeardownContext) before_request() {
	teardown_event('before')
	// Answer before routing, to cover the `done` early return.
	if ctx.req.url == '/answered-by-before' {
		ctx.text('early')
	}
}

fn (mut ctx TeardownContext) teardown_request() {
	teardown_event('teardown')
	// The teardown sees the copy the handler mutated, and the response is not on
	// the wire yet, so a header added here reaches the client.
	ctx.set_custom_header('X-Teardown-Marker', ctx.marker) or {}
	if ctx.marker == 'saw-after' {
		seen := ctx.res.header.get_custom('X-After') or { '' }
		ctx.set_custom_header('X-Teardown-Saw-After', seen) or {}
	}
	if ctx.marker == 'panic' {
		panic('teardown failure')
	}
}

@['/ok']
fn (mut app TeardownApp) ok(mut ctx TeardownContext) Result {
	ctx.marker = 'ok'
	teardown_event('handler')
	return ctx.text('ok')
}

@['/saw-after']
fn (mut app TeardownApp) saw_after(mut ctx TeardownContext) Result {
	ctx.marker = 'saw-after'
	teardown_event('handler')
	return ctx.text('saw-after')
}

@['/only-get']
fn (mut app TeardownApp) only_get(mut ctx TeardownContext) Result {
	ctx.marker = 'only-get'
	return ctx.text('got it')
}

@['/panic']
fn (mut app TeardownApp) panicking_handler(mut ctx TeardownContext) Result {
	ctx.marker = 'panic'
	panic('handler failure')
}

@['/deferred']
fn (mut app TeardownApp) deferred(mut ctx TeardownContext) Result {
	ctx.marker = 'deferred'
	teardown_event('handler')
	return ctx.after(0, teardown_deferred_answer, 0)
}

fn teardown_deferred_answer(mut ctx Context, _arg u64) {
	teardown_event('callback')
	ctx.text('late')
}

fn (mut app TeardownApp) halting_middleware(mut ctx TeardownContext) bool {
	teardown_event('halt')
	ctx.text('halted')
	return false
}

fn (mut app TeardownApp) recording_after_middleware(mut ctx TeardownContext) bool {
	teardown_event('after')
	ctx.set_custom_header('X-After', 'ran') or {}
	return true
}

fn render_teardown(mut app TeardownApp, path string, method http.Method) !&Context {
	return render_request[TeardownApp, TeardownContext](mut app, http.Request{
		method: method
		url:    path
	})
}

fn test_teardown_runs_after_a_normal_handler() {
	drain_teardown_events()
	mut app := TeardownApp{}
	ctx := render_teardown(mut app, '/ok', .get)!
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'ok'
	assert drain_teardown_events() == ['before', 'handler', 'teardown']
	assert ctx.res.header.get_custom('X-Teardown-Marker') or { '' } == 'ok'
}

fn test_teardown_runs_when_before_request_answers() {
	drain_teardown_events()
	mut app := TeardownApp{}
	ctx := render_teardown(mut app, '/answered-by-before', .get)!
	assert ctx.res.body == 'early'
	assert drain_teardown_events() == ['before', 'teardown']
}

fn test_teardown_runs_after_the_after_middleware() {
	drain_teardown_events()
	mut app := TeardownApp{}
	app.use(handler: app.recording_after_middleware, after: true)
	ctx := render_teardown(mut app, '/saw-after', .get)!
	assert ctx.res.body == 'saw-after'
	assert drain_teardown_events() == ['before', 'handler', 'after', 'teardown']
	assert ctx.res.header.get_custom('X-Teardown-Saw-After') or { '' } == 'ran'
}

fn test_teardown_runs_when_a_before_middleware_sends_the_response() {
	drain_teardown_events()
	mut app := TeardownApp{}
	app.use(handler: app.halting_middleware)
	app.use(handler: app.recording_after_middleware, after: true)
	ctx := render_teardown(mut app, '/ok', .get)!
	assert ctx.res.body == 'halted'
	// The after-middleware is skipped for a halted request; the teardown is not.
	assert drain_teardown_events() == ['before', 'halt', 'teardown']
}

fn test_teardown_runs_for_a_missing_route() {
	drain_teardown_events()
	mut app := TeardownApp{}
	ctx := render_teardown(mut app, '/missing', .get)!
	assert ctx.res.status_code == int(http.Status.not_found)
	assert drain_teardown_events() == ['before', 'teardown']
}

fn test_teardown_runs_for_a_wrong_method() {
	drain_teardown_events()
	mut app := TeardownApp{}
	ctx := render_teardown(mut app, '/only-get', .post)!
	assert ctx.res.status_code == int(http.Status.method_not_allowed)
	assert ctx.res.header.get(.allow) or { '' } == 'GET'
	assert drain_teardown_events() == ['before', 'teardown']
}

fn test_teardown_runs_when_the_handler_panics() {
	drain_teardown_events()
	mut app := TeardownApp{}
	ctx := render_teardown(mut app, '/panic', .get)!
	assert ctx.res.status_code == int(http.Status.internal_server_error)
	assert ctx.res.body == 'Internal Server Error'
	assert drain_teardown_events() == ['before', 'teardown']
}

fn test_teardown_runs_for_a_deferred_response() {
	drain_teardown_events()
	mut app := TeardownApp{}
	ctx := render_teardown(mut app, '/deferred', .get)!
	// Without a live transport `after` answers inline, so the callback runs first.
	// With one, the timer fires after the teardown: see tests/teardown_deferred_test.v.
	assert ctx.res.body == 'late'
	assert drain_teardown_events() == ['before', 'handler', 'callback', 'teardown']
}

fn test_teardown_runs_once_for_a_nested_controller() {
	drain_teardown_events()
	mut leaf := &TeardownLeaf{}
	mut app := TeardownNestedApp{}
	app.register_controller[TeardownLeaf, TeardownContext]('/nested', mut leaf) or {
		panic(err)
	}
	ctx := render_request[TeardownNestedApp, TeardownContext](mut app, http.Request{
		method: .get
		url:    '/nested/leaf'
	})!
	assert ctx.res.body == 'leaf'
	assert drain_teardown_events() == ['before', 'teardown']
}

fn test_a_panicking_teardown_does_not_stop_the_next_request() {
	drain_teardown_events()
	mut app := TeardownApp{}
	first := render_teardown(mut app, '/panic', .get)!
	assert first.res.status_code == int(http.Status.internal_server_error)
	assert drain_teardown_events() == ['before', 'teardown']
	// The teardown panicked above. The next request must still be served.
	second := render_teardown(mut app, '/ok', .get)!
	assert second.res.status_code == int(http.Status.ok)
	assert second.res.body == 'ok'
	assert drain_teardown_events() == ['before', 'handler', 'teardown']
}

fn test_teardown_does_not_run_for_a_static_file() {
	drain_teardown_events()
	dir := os.join_path(os.temp_dir(), 'veb-teardown-static-${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	asset := os.join_path(dir, 'asset.txt')
	os.write_file(asset, 'static')!
	mut app := TeardownApp{}
	app.serve_static('/asset.txt', asset) or { panic(err) }
	ctx := render_teardown(mut app, '/asset.txt', .get)!
	assert ctx.return_type == .file
	assert ctx.return_file == asset
	// A static hit is answered before routing, so the bracket never opens.
	assert drain_teardown_events() == []
}

fn test_teardown_runs_for_a_static_file_served_by_a_controller() {
	drain_teardown_events()
	dir := os.join_path(os.temp_dir(), 'veb-teardown-controller-static-${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	asset := os.join_path(dir, 'asset.txt')
	os.write_file(asset, 'static')!
	mut ctrl := &TeardownStaticController{}
	ctrl.serve_static('/asset.txt', asset) or { panic(err) }
	mut app := TeardownNestedApp{}
	app.register_controller[TeardownStaticController, TeardownContext]('/ctrl', mut ctrl) or {
		panic(err)
	}
	ctx := render_request[TeardownNestedApp, TeardownContext](mut app, http.Request{
		method: .get
		url:    '/ctrl/asset.txt'
	})!
	assert ctx.return_type == .file
	assert ctx.return_file == asset
	// A controller's static files are served inside dispatch, so both hooks run.
	assert drain_teardown_events() == ['before', 'teardown']
}

struct TeardownStaticController {
	Controller
	StaticHandler
}

struct TeardownLeaf {
	Controller
}

struct TeardownNestedApp {
	Controller
	Middleware[TeardownContext]
}

@['/leaf'; get]
fn (mut app TeardownLeaf) leaf(mut ctx TeardownContext) Result {
	return ctx.text('leaf')
}
