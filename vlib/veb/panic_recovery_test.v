// panic_recovery_test.v - a panicking handler must not take the process down.
//
// `handle_route` runs every request handler, and before this change nothing
// between it and the accept loop recovered a panic: one bad index, one failed
// unwrap written with `!`, or one nil map access in any handler ended the
// server. `render_request` is used here rather than a listener because the
// outcome is identical on both paths - the panic unwinds into the same defer -
// and because the test that the server still serves afterwards needs two
// sequential requests through one process.
module veb

import fasthttp
import net.http
import os

struct PanickingApp {
	Middleware[PanickingContext]
}

struct PanickingContext {
	Context
}

struct CustomServerErrorApp {}

struct CustomServerErrorContext {
	Context
}

@['/boom']
fn (mut app PanickingApp) boom(mut ctx PanickingContext) Result {
	items := ['a', 'b']
	// An out-of-range read stands in for any handler bug that panics.
	return ctx.text(items[9])
}

@['/custom-boom']
fn (mut app CustomServerErrorApp) custom_boom(mut _ctx CustomServerErrorContext) Result {
	panic('custom server error dispatch')
}

fn (mut ctx CustomServerErrorContext) server_error(msg string) Result {
	ctx.set_custom_header('X-Custom-Server-Error', msg) or {}
	return ctx.Context.server_error(msg)
}

@['/survives']
fn (mut app PanickingApp) survives(mut ctx PanickingContext) Result {
	return ctx.text('alive')
}

@['/prepared-text']
fn (mut app PanickingApp) prepared_text(mut ctx PanickingContext) Result {
	ctx.text('private partial response'.repeat(3))
	panic('failure after text')
}

@['/prepared-html']
fn (mut app PanickingApp) prepared_html(mut ctx PanickingContext) Result {
	ctx.set_content_type('application/partial')
	ctx.set_header(.content_length, '999')
	ctx.set_header(.content_encoding, 'gzip')
	ctx.set_header(.transfer_encoding, 'chunked')
	ctx.set_header(.trailer, 'X-Checksum')
	ctx.set_header(.content_range, 'bytes 0-998/999')
	ctx.set_header(.accept_ranges, 'bytes')
	ctx.set_header(.content_disposition, 'attachment; filename="partial.html"')
	ctx.set_header(.etag, '"partial"')
	ctx.set_header(.last_modified, 'Wed, 21 Oct 2015 07:28:00 GMT')
	ctx.set_header(.cache_control, 'public, max-age=3600')
	ctx.set_header(.expires, 'Wed, 21 Oct 2037 07:28:00 GMT')
	ctx.set_header(.age, '60')
	ctx.set_header(.location, '/partial')
	ctx.already_compressed = true
	ctx.set_custom_header('X-Request-ID', 'panic-test') or { panic(err) }
	ctx.set_header(.access_control_allow_origin, 'https://example.test')
	ctx.html('<html>private partial response</html>')
	panic('failure after html')
}

@['/prepared-headers']
fn (mut app PanickingApp) prepared_headers(mut ctx PanickingContext) Result {
	ctx.set_header(.content_type, 'application/json')
	ctx.set_header(.content_length, '999')
	panic('failure before body')
}

@['/prepared-file']
fn (mut app PanickingApp) prepared_file(mut ctx PanickingContext) Result {
	ctx.file(os.join_path(@VMODROOT, 'vlib', 'veb', 'tests', 'testdata', 'root.txt'))
	panic('failure after file')
}

@['/manual-takeover']
fn (mut app PanickingApp) manual_takeover(mut ctx PanickingContext) Result {
	ctx.takeover_conn()
	ctx.text('owned response')
	panic('failure after manual takeover')
}

@['/reusable-takeover']
fn (mut app PanickingApp) reusable_takeover(mut ctx PanickingContext) Result {
	ctx.takeover_conn_reusable()
	ctx.text('owned response')
	panic('failure after reusable takeover')
}

// panic_request renders one path through the same path a server request takes.
fn panic_request(path string) &Context {
	mut app := PanickingApp{}
	return render_request[PanickingApp, PanickingContext](mut app, http.Request{
		method: .get
		url:    path
	}) or { panic(err) }
}

fn test_panicking_handler_answers_500_instead_of_exiting() {
	ctx := panic_request('/boom')
	assert_panic_response(ctx)
}

fn panicking_after_middleware(mut ctx PanickingContext) bool {
	if ctx.req.header.contains_custom('X-Boom') {
		ctx.set_header(.content_encoding, 'gzip')
		ctx.already_compressed = true
		panic('failure in after middleware')
	}
	return true
}

fn unreached_after_middleware(mut ctx PanickingContext) bool {
	ctx.set_custom_header('X-After-Panic', 'unexpected') or { panic(err) }
	return true
}

fn test_panicking_after_middleware_answers_500_and_keeps_serving() {
	for route_specific in [false, true] {
		mut app := PanickingApp{}
		if route_specific {
			app.route_use('/survives', handler: panicking_after_middleware, after: true)
			app.route_use('/survives', handler: unreached_after_middleware, after: true)
		} else {
			app.use(handler: panicking_after_middleware, after: true)
			app.use(handler: unreached_after_middleware, after: true)
		}
		ctx := render_request[PanickingApp, PanickingContext](mut app, http.Request{
			method: .get
			url:    '/survives'
			header: http.new_custom_header_from_map({
				'X-Boom': '1'
			}) or { panic(err) }
		}) or { panic(err) }
		assert_panic_response(ctx)
		assert !ctx.res.header.contains(.content_encoding)
		assert !ctx.res.header.contains_custom('X-After-Panic')

		next := render_request[PanickingApp, PanickingContext](mut app, http.Request{
			method: .get
			url:    '/survives'
		}) or { panic(err) }
		assert next.res.status_code == int(http.Status.ok)
		assert next.res.body == 'alive'
		assert next.res.header.get_custom('X-After-Panic') or { '' } == 'unexpected'
	}
}

fn test_panic_recovery_uses_custom_server_error_context_method() {
	mut app := CustomServerErrorApp{}
	ctx := render_request[CustomServerErrorApp, CustomServerErrorContext](mut app, http.Request{
		method: .get
		url:    '/custom-boom'
	}) or { panic(err) }
	assert ctx.res.status_code == int(http.Status.internal_server_error)
	assert ctx.res.body == 'Internal Server Error'
	assert ctx.res.header.get_custom('X-Custom-Server-Error') or { '' } == 'Internal Server Error'
}

fn assert_panic_response(ctx &Context) {
	assert ctx.res.status_code == int(http.Status.internal_server_error)
	assert ctx.res.body == 'Internal Server Error'
	assert ctx.res.header.get(.content_type) or { '' } == 'text/plain'
	assert ctx.res.header.get(.content_length) or { '' } == ctx.res.body.len.str()
	assert ctx.return_type == .normal
	assert ctx.return_file == ''
	assert !ctx.already_compressed
	raw := ctx.res.bytestr()
	assert raw.starts_with('HTTP/1.1 500 Internal Server Error\r\n')
	assert raw.ends_with('\r\n\r\nInternal Server Error')
}

fn test_panic_replaces_a_prepared_text_body() {
	assert_panic_response(panic_request('/prepared-text'))
}

fn test_panic_replaces_prepared_response_metadata_and_preserves_other_headers() {
	ctx := panic_request('/prepared-html')
	assert_panic_response(ctx)
	for header in [http.CommonHeader.content_encoding, .transfer_encoding, .trailer, .content_range,
		.content_disposition, .accept_ranges, .etag, .last_modified, .cache_control, .expires,
		.age, .location] {
		assert !ctx.res.header.contains(header), '${header} survived the panic'
	}
	assert ctx.res.header.get_custom('X-Request-ID') or { '' } == 'panic-test'
	assert ctx.res.header.get(.access_control_allow_origin) or { '' } == 'https://example.test'
}

fn test_panic_discards_headers_prepared_before_a_response_body() {
	assert_panic_response(panic_request('/prepared-headers'))
}

fn test_panic_discards_a_prepared_file_response() {
	assert_panic_response(panic_request('/prepared-file'))
}

fn test_panic_does_not_replace_a_taken_over_response() {
	for path in ['/manual-takeover', '/reusable-takeover'] {
		ctx := panic_request(path)
		assert ctx.takeover_mode != .none
		assert ctx.res.status_code == int(http.Status.ok)
		assert ctx.res.body == 'owned response'
		assert ctx.res.header.get(.content_length) or { '' } == '14'
	}
}

fn test_panic_response_writer_does_not_stream_the_prepared_file() {
	mut app := PanickingApp{}
	routes := generate_routes[PanickingApp, PanickingContext](app) or { panic(err) }
	params := RequestParams{
		global_app: unsafe { voidptr(&app) }
		routes:     &routes
	}
	for path in ['/survives', '/prepared-file'] {
		mut out := []u8{}
		mut control := fasthttp.ResponseControl{}
		step := parallel_append_handler[PanickingApp, PanickingContext](fasthttp.HttpRequest{
			buffer:         'GET ${path} HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n'.bytes()
			client_conn_fd: -1
			user_data:      unsafe { voidptr(&params) }
		}, mut out, unsafe { nil }, mut control)
		assert step == .done
		assert control.file_path == ''
		assert control.should_close
		raw := out.bytestr()
		if path == '/survives' {
			assert raw.starts_with('HTTP/1.1 200 OK\r\n')
			assert raw.ends_with('\r\n\r\nalive')
		} else {
			assert raw.starts_with('HTTP/1.1 500 Internal Server Error\r\n')
			assert raw.contains('Content-Length: 21\r\n')
			assert raw.ends_with('\r\n\r\nInternal Server Error')
		}
	}
}

fn test_the_render_path_still_serves_after_a_handler_panics() {
	// The load-bearing pair. Before the recovery defer, the first line below
	// ended the process and the second could never run.
	boom := panic_request('/boom')
	assert boom.res.status_code == int(http.Status.internal_server_error)

	ctx := panic_request('/survives')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'alive'
}

// teardown_request brackets a routed request.
//
// `render_request` reaches the same `dispatch_route` defer as every backend, and
// the panic cases need two requests in one process. The deferred ordering with a
// live transport is in `tests/teardown_deferred_test.v`.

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
