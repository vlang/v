module veb

import net
import net.http
import time
import fasthttp
import os

const after_test_delay_ms = 40
const after_minimum_delay = $if windows {
	// Windows Sleep can round down by one system clock tick.
	24 * time.millisecond
} $else {
	after_test_delay_ms * time.millisecond
}

struct AfterApp {
	gate_callback bool
}

struct AfterContext {
	Context
}

struct AfterTimerProbe {
	marks    chan u64  = chan u64{cap: 4}
	released chan bool = chan bool{cap: 1}
}

const after_live_probe = &AfterTimerProbe{}
const after_chain_probe = &AfterTimerProbe{}

fn (probe &AfterTimerProbe) mark() {
	probe.marks <- time.sys_mono_now()
}

fn (probe &AfterTimerProbe) wait_for_dispatch() {
	select {
		_ := <-probe.released {
		}
		3 * time.second {
			panic('request dispatch did not return before the timer callback')
		}
	}
}

fn (probe &AfterTimerProbe) check_delay() {
	mut armed := u64(0)
	mut fired := u64(0)
	assert probe.marks.try_pop(mut armed) == .success
	assert probe.marks.try_pop(mut fired) == .success
	elapsed := time.Duration(fired - armed)
	assert elapsed >= after_minimum_delay, 'timer fired after only ${elapsed}'
}

fn after_answer(mut ctx Context, arg u64) {
	ctx.text('late:${arg}')
}

fn after_live_answer(mut ctx Context, arg u64) {
	after_live_probe.mark()
	after_live_probe.wait_for_dispatch()
	after_answer(mut ctx, arg)
}

fn after_chain(mut ctx Context, arg u64) {
	if arg == 0 {
		ctx.after(0, after_chain, 1)
		return
	}
	ctx.text('chained:${arg}')
}

@['/delay']
fn (mut app AfterApp) delay(mut ctx AfterContext) Result {
	if app.gate_callback {
		after_live_probe.mark()
		return ctx.after(after_test_delay_ms, after_live_answer, 7)
	}
	return ctx.after(after_test_delay_ms, after_answer, 7)
}

@['/chain']
fn (mut app AfterApp) chain(mut ctx AfterContext) Result {
	after_chain_probe.mark()
	return ctx.after(after_test_delay_ms, after_chain_live, 0)
}

@['/immediate']
fn (mut app AfterApp) immediate(mut ctx AfterContext) Result {
	return ctx.after(0, after_chain, 0)
}

fn after_chain_live(mut ctx Context, arg u64) {
	after_chain_probe.mark()
	if arg == 0 {
		after_chain_probe.wait_for_dispatch()
		after_chain_probe.mark()
		ctx.after(after_test_delay_ms, after_chain_live, 1)
		return
	}
	ctx.text('chained:${arg}')
}

fn after_inline_ctx() Context {
	return Context{
		req:   http.Request{
			method: .get
			url:    '/delayed'
			header: http.new_header()
		}
		query: {}
		form:  {}
		files: {}
		res:   http.Response{
			header: http.new_header()
		}
	}
}

fn test_after_without_transport_answers_inline() {
	mut ctx := after_inline_ctx()
	ctx.after(0, after_answer, 7)
	assert ctx.done
	assert ctx.takeover_mode == .none
	assert ctx.res.body == 'late:7'
	assert ctx.res.status_code == int(http.Status.ok)
}

fn test_after_without_transport_waits_at_least_ms() {
	mut ctx := after_inline_ctx()
	timer := time.new_stopwatch()
	ctx.after(after_test_delay_ms, after_answer, 1)
	elapsed := timer.elapsed()
	assert elapsed >= after_minimum_delay, 'deferred response answered after ${elapsed}'
	assert ctx.res.body == 'late:1'
}

fn test_after_without_transport_treats_nonpositive_delay_as_now() {
	mut ctx := after_inline_ctx()
	ctx.after(-5, after_answer, 2)
	assert ctx.done
	assert ctx.res.body == 'late:2'
}

fn test_after_without_transport_supports_rearming() {
	mut ctx := after_inline_ctx()
	ctx.after(0, after_chain, 0)
	assert ctx.done
	assert ctx.res.body == 'chained:1'
}

// after_live_pair returns a connected loopback pair: the server fd for veb's
// timer thread to own, the client end for the test to read, and the listener
// for the caller to close. Nothing here touches the test prohibited paths:
// localhost TCP works on every OS veb tests run on.
fn after_live_pair() !(int, &net.TcpConn, &net.TcpListener) {
	mut ln := net.listen_tcp(.ip, '127.0.0.1:0')!
	addr := ln.addr()!.str()
	ch := chan &net.TcpConn{cap: 1}
	spawn fn (dial_addr string, dialed chan &net.TcpConn) {
		conn := net.dial_tcp(dial_addr) or { panic('dial ${dial_addr}: ${err}') }
		dialed <- conn
	}(addr, ch)
	mut srv := ln.accept()!
	fd := srv.handle
	// Ownership of the accepted socket passes to veb's timer thread through
	// the fd; this wrapper is intentionally never closed.
	cli := <-ch
	return fd, cli, ln
}

fn after_live_request(fd int) &Context {
	mut app := &AfterApp{
		gate_callback: true
	}
	routes := generate_routes[AfterApp, AfterContext](app) or { panic(err) }
	params := RequestParams{
		routes: &routes
	}
	return handle_request_and_route[AfterApp, AfterContext](mut app, http.Request{
		method: .get
		url:    '/delay'
		header: http.new_header_from_map({
			http.CommonHeader.host: '127.0.0.1'
		})
	}, fd, params)
}

fn after_read_until(mut cli net.TcpConn, marker string) string {
	// The head and the body can arrive in separate segments: keep reading
	// until the marker (the end of the body) is in, or the peer goes away.
	mut raw := ''
	mut buf := []u8{len: 4096}
	for _ in 0 .. 16 {
		n := cli.read(mut buf) or { break }
		if n <= 0 {
			break
		}
		raw += buf[..n].bytestr()
		if raw.contains(marker) {
			break
		}
	}
	return raw
}

fn test_after_live_transport_returns_immediately_and_answers_late() {
	fd, mut cli, mut ln := after_live_pair()!
	defer {
		ln.close() or {}
		cli.close() or {}
	}
	cli.set_read_timeout(10 * time.second)
	completed := after_live_request(fd)
	assert completed.takeover_mode == .manual

	// The callback can send its reply only after the dispatcher has returned.
	after_live_probe.released <- true
	resp := after_read_until(mut cli, 'late:7')
	assert resp.contains('late:7'), 'unexpected deferred response: ${resp}'
	after_live_probe.check_delay()

	// The timer closes the connection after the single deferred response.
	eof_timer := time.new_stopwatch()
	mut eof_buf := []u8{len: 64}
	n := cli.read(mut eof_buf) or { 0 }
	assert n == 0, 'connection should be closed after the deferred response'
	assert eof_timer.elapsed() < 2 * time.second, 'EOF took too long: the connection was not closed'
}

fn test_after_live_transport_supports_rearming() {
	fd, mut cli, mut ln := after_live_pair()!
	defer {
		ln.close() or {}
		cli.close() or {}
	}
	cli.set_read_timeout(10 * time.second)
	mut app := &AfterApp{}
	routes := generate_routes[AfterApp, AfterContext](app) or { panic(err) }
	params := RequestParams{
		routes: &routes
	}
	completed := handle_request_and_route[AfterApp, AfterContext](mut app, http.Request{
		method: .get
		url:    '/chain'
		header: http.new_header_from_map({
			http.CommonHeader.host: '127.0.0.1'
		})
	}, fd, params)
	assert completed.takeover_mode == .manual

	after_chain_probe.released <- true
	resp := after_read_until(mut cli, 'chained:1')
	assert resp.contains('chained:1'), 'unexpected re-armed response: ${resp}'
	after_chain_probe.check_delay()
	after_chain_probe.check_delay()
}

fn test_after_append_handler_zero_delay_rearming_owns_request_arena() {
	mut app := &AfterApp{}
	routes := generate_routes[AfterApp, AfterContext](app)!
	params := &RequestParams{
		global_app: voidptr(app)
		routes:     &routes
	}
	raw := 'GET /immediate HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n'.bytes()
	state := make_response_writer_state[AfterApp]()
	for _ in 0 .. 16 {
		fd, mut cli, mut ln := after_live_pair()!
		cli.set_read_timeout(10 * time.second)
		mut out := []u8{}
		mut ctl := fasthttp.ResponseControl{}
		step := parallel_append_handler[AfterApp, AfterContext](fasthttp.HttpRequest{
			buffer:         raw
			client_conn_fd: fd
			user_data:      voidptr(params)
		}, mut out, state, mut ctl)
		assert step == .done
		assert ctl.takeover_mode == .manual
		assert out.len == 0
		resp := after_read_until(mut cli, 'chained:1')
		assert resp.count('HTTP/1.1') == 1, resp
		assert resp.contains('chained:1'), resp
		mut eof_buf := []u8{len: 64}
		assert cli.read(mut eof_buf) or { 0 } == 0
		cli.close() or {}
		ln.close() or {}
	}
}

fn test_after_deferred_context_survives_writer_slot_reuse() {
	state_ptr := make_response_writer_state[AfterApp]()
	if state_ptr == unsafe { nil } { return }
	mut state := unsafe { &ResponseWriterState(state_ptr) }
	fd, mut cli, mut ln := after_live_pair()!
	defer {
		cli.close() or {}
		ln.close() or {}
	}
	cli.set_read_timeout(10 * time.second)
	mut app := &AfterApp{}
	routes := generate_routes[AfterApp, AfterContext](app)!
	params := RequestParams{ routes: &routes, defer_after_timer: true }
	mut deferred := handle_request_and_route_with_writer[AfterApp, AfterContext](mut app,
		http.Request{ url: '/delay' }, fd, params, &state.context)
	assert voidptr(deferred) != voidptr(&state.context)
	assert deferred.deferred
	// Reuse the slot before allowing the timer to run, without relying on timing.
	next := handle_request_and_route_with_writer[AfterApp, AfterContext](mut app,
		http.Request{ url: '/immediate' }, 0, params, &state.context)
	assert next.res.body == 'chained:1'
	assert deferred.req.url == '/delay'
	assert deferred.deferred_ms == after_test_delay_ms
	// The slot has already been reused. Start the saved callback on the next timer turn.
	deferred.deferred_ms = 0
	gc_collect()
	worker := spawn after_timer(mut deferred, unsafe { nil })
	response := after_read_until(mut cli, 'late:7')
	worker.wait()
	assert response.contains('late:7'), response
}

// takeover_live_pair returns a connected listener/accepted/dialer triple. The
// accepted (server-side) socket emulates what the fasthttp backends hand to
// takeover: a non-blocking client fd (accept4(SOCK_NONBLOCK) on Linux,
// set_nonblocking right after accept on BSD).
fn takeover_live_pair() (&net.TcpListener, &net.TcpConn, &net.TcpConn) {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0') or { panic(err) }
	address := listener.addr() or {
		listener.close() or {}
		panic(err)
	}
	mut dialer := net.dial_tcp(address.str()) or {
		listener.close() or {}
		panic(err)
	}
	mut accepted := listener.accept() or {
		dialer.close() or {}
		listener.close() or {}
		panic(err)
	}
	accepted.set_blocking(false) or { panic(err) }
	return listener, accepted, dialer
}

// test_takeover_conn_leaves_the_socket_non_blocking guards vlang/v#32329: the
// write timeout only applies when send() reports it would block, which never
// happens on a blocking socket, so a stalled client would keep the writer
// blocked indefinitely. Takeover must leave the client socket non-blocking.
fn test_takeover_conn_leaves_the_socket_non_blocking() {
	listener, accepted, mut dialer := takeover_live_pair()
	defer {
		listener.close() or {}
		dialer.close() or {}
	}
	fd := accepted.handle
	mut ctx := Context{
		client_fd: fd
	}
	ctx.takeover_conn()
	assert ctx.takeover_mode == .manual
	assert ctx.conn != unsafe { nil }
	assert ctx.conn.is_blocking == false
	assert ctx.conn.read_timeout == 30 * time.second
	assert ctx.conn.write_timeout == 30 * time.second
	$if !windows {
		flags := C.fcntl(fd, C.F_GETFL, 0)
		assert flags != -1
		assert flags & C.O_NONBLOCK != 0, 'takeover must leave the client socket non-blocking, so the write timeout applies'
	}
	// `accepted` still points at the same fd; close it exactly once, via ctx.conn.
	ctx.conn.close() or {}
}

// test_takeover_conn_switches_an_existing_conn_to_non_blocking covers the
// second prepare_takeover_conn branch: a conn that arrived in blocking mode
// (e.g. from listener.accept()) must be normalized to non-blocking as well.
fn test_takeover_conn_switches_an_existing_conn_to_non_blocking() {
	listener, mut accepted, mut dialer := takeover_live_pair()
	defer {
		listener.close() or {}
		dialer.close() or {}
	}
	accepted.set_blocking(true) or { panic(err) }
	mut ctx := Context{
		conn: accepted
	}
	ctx.takeover_conn()
	assert ctx.takeover_mode == .manual
	assert ctx.conn.is_blocking == false
	assert ctx.conn.read_timeout == 30 * time.second
	assert ctx.conn.write_timeout == 30 * time.second
	$if !windows {
		flags := C.fcntl(accepted.handle, C.F_GETFL, 0)
		assert flags != -1
		assert flags & C.O_NONBLOCK != 0, 'takeover must switch an existing conn to non-blocking, so the write timeout applies'
	}
	accepted.close() or {}
}

// A panicking handler must not take the process down.
//
// `handle_route` runs every request handler, and before this change nothing
// between it and the accept loop recovered a panic: one bad index, one failed
// unwrap written with `!`, or one nil map access in any handler ended the
// server. `render_request` is used here rather than a listener because the
// outcome is identical on both paths - the panic unwinds into the same defer -
// and because the test that the server still serves afterwards needs two
// sequential requests through one process.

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
	assert ctx.res.header.get(.allow) or { '' } == 'GET,HEAD'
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

fn test_teardown_runs_for_a_static_file() {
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
	// App static files are served inside dispatch, after the global
	// middleware, so the bracket opens and closes around them.
	assert drain_teardown_events() == ['before', 'teardown']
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
