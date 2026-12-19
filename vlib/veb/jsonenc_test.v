module veb

import json2 as json
import math
import net.http
import compress.gzip
import compress.zstd
import encoding.utf8
import os
import time

struct JsonencUser {
	id     int
	name   string
	email  string
	active bool
	score  f64
}

struct JsonencNested {
	user JsonencUser
	tags []string
	meta map[string]string
}

fn test_json_encode_into_matches_encode_for_structs() {
	val := JsonencUser{
		id:     7
		name:   'ada "l" \\ test'
		email:  'ada@example.com'
		active: true
		score:  0.1 + 0.2
	}
	mut buf := []u8{cap: 2048}
	json_encode_into(val, mut buf)
	assert buf.bytestr() == json.encode(val)
}

fn test_json_encode_into_matches_encode_for_nested_arrays_maps() {
	val := JsonencNested{
		user: JsonencUser{
			id:     1
			name:   'grace'
			email:  'grace@example.com'
			active: false
			score:  1.5
		}
		tags: ['a', 'b"c', 'ünïcödé']
		meta: {
			'role':  'admin'
			'empty': ''
		}
	}
	mut buf := []u8{cap: 2048}
	json_encode_into(val, mut buf)
	assert buf.bytestr() == json.encode(val)

	mut listbuf := []u8{cap: 4096}
	users := [
		JsonencUser{
			id:     1
			name:   'a'
			email:  'a@x.io'
			active: true
			score:  2.0
		},
		JsonencUser{
			id:     2
			name:   'b'
			email:  'b@x.io'
			active: false
			score:  1e-7
		},
		JsonencUser{
			id:     3
			name:   'c'
			email:  'c@x.io'
			active: true
			score:  1e21
		},
	]
	json_encode_into(users, mut listbuf)
	assert listbuf.bytestr() == json.encode(users)
}

fn test_json_encode_into_matches_encode_for_float_edge_cases() {
	// Shortest round-trip, compact exponents, `.0` trimming, NaN/Inf to null:
	// all inherited from json2, pinned here so a future fast path cannot drift.
	for f in [0.0, 1.5, 0.1 + 0.2, 1e-7, 1e21, -2.5e-10, 100.0] {
		mut buf := []u8{cap: 64}
		json_encode_into(f, mut buf)
		assert buf.bytestr() == json.encode(f), 'float ${f}'
	}
	mut nanbuf := []u8{cap: 16}
	json_encode_into(math.nan(), mut nanbuf)
	assert nanbuf.bytestr() == 'null'
}

fn test_json_encode_into_matches_encode_for_error_envelope() {
	// This is the exact shape `Context.error_with` sends; any fast path must
	// reproduce it byte-for-byte or API clients see a different contract.
	msg := 'boom "quoted" \\ backslash'
	mut buf := []u8{cap: 128}
	json_encode_into({
		'error': msg
	}, mut buf)
	assert buf.bytestr() == json.encode({
		'error': msg
	})
}

fn test_json_encode_into_reuses_buffer_capacity() {
	mut buf := []u8{cap: 2048}
	before := buf.cap
	val := JsonencUser{
		id:     9
		name:   'reuse'
		email:  'r@x.io'
		active: true
		score:  3.25
	}
	for _ in 0 .. 10 {
		buf.clear()
		json_encode_into(val, mut buf)
	}
	assert buf.cap == before
	assert buf.bytestr() == json.encode(val)
}

fn jsonenc_ctx() Context {
	// Same shape as the helper in middleware_response_lifetime_test.v (helpers are not
	// shared across _test.v programs): no socket, response ready to fill.
	return Context{
		req:   http.Request{
			method: .get
			url:    '/'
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

fn test_json_buf_matches_json_response() {
	mut buf := []u8{cap: 2048}
	val := JsonencUser{
		id:     42
		name:   'lin'
		email:  'lin@x.io'
		active: false
		score:  9.75
	}
	mut ctx := jsonenc_ctx()
	ctx.json_buf(val, mut buf)
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == json.encode(val)
	got := ctx.res.header.get(.content_type) or { '' }
	assert got == 'application/json'
	// The body owns its copy: reusing the buffer must not corrupt it.
	buf.clear()
	json_encode_into('other', mut buf)
	assert ctx.res.body == json.encode(val)
}

fn test_json_buf_matches_error_with_envelope() {
	mut ctx := jsonenc_ctx()
	ctx.res.set_status(.internal_server_error)
	mut buf := []u8{cap: 128}
	ctx.json_buf({
		'error': 'boom'
	}, mut buf)
	assert ctx.res.status_code == int(http.Status.internal_server_error)
	assert ctx.res.body == '{"error":"boom"}'
}

// `render_request`, the in-process render path.
//
// The point of these tests is that a route can be rendered without a listener.
// veb's own suite has done this by hand since long before this helper existed
// (route_arguments_and_cors_test.v and
// middleware_response_lifetime_test.v both build a `RequestParams` and call the
// dispatcher directly); these tests pin the single public way to do it, so an app
// does not have to know veb's internals to test a route or export a site.
//
// The last test is the one that would fail if `render_request` ever started a
// server: it renders, then asserts the context's connection is nil. A helper
// that quietly opened a port would still pass every assertion below, which is
// exactly why it gets one of its own.
// VrenderApp is deliberately small. The point is the entry path, not the routes.
struct VrenderApp {
	veb.StaticHandler
}

struct VrenderContext {
	veb.Context
}

@['/']
fn (mut app VrenderApp) index(mut ctx VrenderContext) Result {
	return ctx.text('home')
}

@['/docs/getting-started']
fn (mut app VrenderApp) getting_started(mut ctx VrenderContext) Result {
	return ctx.text('getting started')
}

// vrender_request renders one URL through the same path a server request takes.
fn vrender_request(url string) &Context {
	mut app := VrenderApp{}
	return render_request[VrenderApp, VrenderContext](mut app, http.Request{
		method: .get
		url:    url
	}) or { panic(err) }
}

fn test_render_request_answers_the_route_body() {
	assert vrender_request('/').res.body == 'home'
	assert vrender_request('/docs/getting-started').res.body == 'getting started'
}

fn test_render_request_reports_a_200_for_a_route_that_answered() {
	// Not merely "not an error": `res.status_code` is filled by the same
	// `send_response_to_client` the server path uses, so a route that answered
	// 200 in a browser answers 200 here.
	assert vrender_request('/').res.status_code == int(http.Status.ok)
}

fn test_render_request_of_an_unknown_path_is_a_404() {
	// The export case that matters: a static site writes its 404 page through
	// the same route table, and a renderer that returned an empty body instead
	// of a 404 would ship a blank error page.
	ctx := vrender_request('/no-such-page')
	assert ctx.res.status_code == int(http.Status.not_found)
	assert ctx.res.body != ''
}

fn test_render_request_does_not_open_a_connection() {
	// The load-bearing assertion of this file. `Context.conn` stays nil and
	// `takeover_mode` stays `.none`, so `send_response_to_client` has nothing to
	// write to - which is what makes this usable without a port, and what a
	// future change that "helpfully" started a listener would break.
	ctx := vrender_request('/')
	assert ctx.conn == unsafe { nil }
	assert ctx.takeover_mode == .none
	assert ctx.done
}

fn test_render_request_is_repeatable() {
	// The route table is generated per call, so the second render does not see
	// state left by the first. A static export renders every route in sequence
	// through one app, which is the shape that would leak if it did not.
	mut app := VrenderApp{}
	req := http.Request{
		method: .get
		url:    '/'
	}
	first := render_request[VrenderApp, VrenderContext](mut app, req) or { panic(err) }
	second := render_request[VrenderApp, VrenderContext](mut app, req) or { panic(err) }
	assert first.res.body == second.res.body
}

struct VrenderInvalidApp {}

@['/invalid']
fn (app &VrenderInvalidApp) invalid(mut ctx VrenderContext) string {
	return 'invalid handler'
}

fn test_render_request_reports_invalid_route_configuration() {
	mut app := VrenderInvalidApp{}
	render_request[VrenderInvalidApp, VrenderContext](mut app, http.Request{ url: '/invalid' }) or {
		assert err.msg().contains('invalid return type')
		return
	}
	assert false, 'invalid routes must not produce an empty successful context'
}

struct VrenderControllerApp {
	Controller
}

struct VrenderController {}

struct VrenderExtendedContext {
	Context
mut:
	message string
}

fn (app &VrenderController) index(mut ctx VrenderExtendedContext) Result {
	ctx.message = 'controller response'
	return ctx.text(ctx.message)
}

fn test_render_request_dispatches_registered_controllers() {
	mut app := VrenderControllerApp{}
	mut ctrl := VrenderController{}
	app.register_controller[VrenderController, VrenderExtendedContext]('/nested', mut ctrl) or {
		panic(err)
	}
	ctx := render_request[VrenderControllerApp, VrenderExtendedContext](mut app, http.Request{
		url: '/nested/'
	}) or { panic(err) }
	assert ctx.res.body == 'controller response'
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.conn == unsafe { nil }
}

fn test_render_request_rejects_duplicate_controllers() {
	mut app := VrenderControllerApp{}
	mut first := VrenderController{}
	mut second := VrenderController{}
	app.register_controller[VrenderController, VrenderExtendedContext]('/nested', mut first) or {
		panic(err)
	}
	app.register_controller[VrenderController, VrenderExtendedContext]('/nested', mut second) or {
		panic(err)
	}
	render_request[VrenderControllerApp, VrenderExtendedContext](mut app, http.Request{
		url: '/nested/'
	}) or {
		assert err.msg().contains('duplicate controller')
		return
	}
	assert false, 'conflicting controllers must be reported'
}

// Coverage for `filter_html`, the function the template compiler emits for a
// `$veb.html()` interpolation.
//
// Nothing in the tree calls `filter_html` from a test: the veb template tests
// exercise `$tmpl`-generated code, which reaches it only through the generated
// `veb__filter` wrapper. It is the one place in the module where a
// user-controlled string is turned into markup, so it deserves direct
// assertions.
//
// The compile-time branch is `$if T is string`, and inside it the trusted type
// is recognised by its exact name. That makes the type-dispatch observable, so
// the interesting cases are the ones a caller can actually hit: a plain string,
// a `veb.RawHtml`, a *different* alias of string, and the non-string types that
// fall through to `str()`.

// UntrustedHtml is a second alias of `string`, declared in this module. The
// escaping decision is made by matching the name `veb.RawHtml` exactly, so this
// must be escaped rather than emitted verbatim.
type UntrustedHtml = string

struct Named {
pub:
	name string = 'x'
	age  int    = 7
}

// ---------------------------------------------------------------------
// string: the case that matters
// ---------------------------------------------------------------------

fn test_filter_html_escapes_the_five_special_characters() {
	assert veb.filter_html('<') == '&lt;'
	assert veb.filter_html('>') == '&gt;'
	assert veb.filter_html('&') == '&amp;'
	assert veb.filter_html('"') == '&#34;'
	assert veb.filter_html("'") == '&#39;'
	// All five in one string, in both orders, so the escaping is not
	// order-dependent.
	assert veb.filter_html('<>&"\'') == '&lt;&gt;&amp;&#34;&#39;'
	assert veb.filter_html('\'"&><') == '&#39;&#34;&amp;&gt;&lt;'
}

fn test_filter_html_leaves_text_without_specials_alone() {
	assert veb.filter_html('') == ''
	assert veb.filter_html('plain text') == 'plain text'
	assert veb.filter_html('a b\tc\nd') == 'a b\tc\nd'
	assert veb.filter_html('ünïcödé') == 'ünïcödé'
}

fn test_filter_html_escapes_a_typical_injection_attempt() {
	attack := '<script>alert("xss")</script>'
	out := veb.filter_html(attack)
	assert out == '&lt;script&gt;alert(&#34;xss&#34;)&lt;/script&gt;'
	assert out.contains('<script>') == false
}

// ---------------------------------------------------------------------
// veb.RawHtml is emitted verbatim
// ---------------------------------------------------------------------

fn test_filter_html_emits_raw_html_verbatim() {
	assert veb.filter_html(veb.RawHtml('<b>bold</b>')) == '<b>bold</b>'
	assert veb.filter_html(veb.RawHtml('')) == ''
	// The same text through a plain string is escaped, so the branch really
	// is dispatching on the type and not on the value.
	assert veb.filter_html('<b>bold</b>') == '&lt;b&gt;bold&lt;/b&gt;'
	assert veb.filter_html(veb.RawHtml('<b>bold</b>')) != veb.filter_html('<b>bold</b>')
}

fn test_filter_html_emits_raw_html_verbatim_through_a_variable() {
	raw := veb.RawHtml('<i>x</i>')
	assert veb.filter_html(raw) == '<i>x</i>'
}

fn test_filter_html_escapes_another_alias_of_string() {
	// A caller's own alias of `string` is not the trusted type, so it is
	// escaped even though it holds markup.
	alias := UntrustedHtml('<i>not trusted</i>')
	assert veb.filter_html(alias) == '&lt;i&gt;not trusted&lt;/i&gt;'
	assert veb.filter_html(alias) == veb.filter_html('<i>not trusted</i>')
}

// ---------------------------------------------------------------------
// non-string types fall through to str()
// ---------------------------------------------------------------------

fn test_filter_html_uses_str_for_non_string_types() {
	assert veb.filter_html(42) == '42'
	assert veb.filter_html(-7) == '-7'
	assert veb.filter_html(1.5) == '1.5'
	assert veb.filter_html(true) == 'true'
	assert veb.filter_html(false) == 'false'
	assert veb.filter_html(`A`) == 'A'
}

fn test_filter_html_does_not_escape_the_str_of_a_non_string() {
	// `str()` of a non-string is emitted as-is: the escaping branch is only
	// taken for `string`. This is the documented behaviour, and it is the
	// reason a value that is not a `string` must already be trusted.
	assert veb.filter_html(Named{}) == Named{}.str()
	assert veb.filter_html([1, 2, 3]) == [1, 2, 3].str()
	assert veb.filter_html({
		'a': 1
	}) == {
		'a': 1
	}.str()
}

fn test_filter_html_of_a_string_that_str_renders_differently() {
	// `str()` of a string is the string itself, so the escaping branch and
	// the fallback branch differ only for the special characters.
	s := 'a&b'
	assert veb.filter_html(s) != s.str()
	assert veb.filter_html(veb.RawHtml(s)) == s.str()
}

// One JSON line per response, and nothing else changes.
//
// An access log answers "what did the server do" after the fact: method,
// path, status, bytes, latency and request id, as JSON, on stdout, where
// collectors expect it. The format is a pure function of the finished
// context, so every field is asserted without a server, a clock or stdout;
// render tests then prove the pair lets the request through untouched and
// logs what the client really got.

struct LogApp {
	Middleware[LogContext]
	file_path string
}

struct LogContext {
	Context
}

@['/page']
fn (app &LogApp) page(mut ctx LogContext) Result {
	return ctx.text('page')
}

@['/download']
fn (app &LogApp) download(mut ctx LogContext) Result {
	return ctx.file(app.file_path)
}

// LogSink collects the lines the finish half writes, in place of stdout.
struct LogSink {
mut:
	lines []string
}

fn (sink &LogSink) writer() fn (string) {
	return fn [sink] (line string) {
		unsafe {
			sink.lines << line
		}
	}
}

// use_access_log_with_query registers a pair built in this frame, which is
// gone by the time a request runs.
fn use_access_log_with_query(mut app LogApp, sink &LogSink) {
	log := AccessLog[LogContext]{
		options: AccessLogOptions{
			include_query: true
		}
		write:   sink.writer()
	}
	app.use(log.stamp())
	app.use(log.finish())
}

// log_ctx builds a finished Context with explicit fields, so the format is
// pinned without depending on a clock.
fn log_ctx(method http.Method, url string, status int, body string, start_ns i64, request_id string) Context {
	mut ctx := Context{
		req:   http.Request{
			method: method
			url:    url
			header: http.new_header()
		}
		query: {}
		form:  {}
		files: {}
		res:   http.Response{
			header: http.new_header()
		}
	}
	ctx.res.status_code = status
	ctx.res.body = body
	ctx.access_log_start_ns = start_ns
	if request_id != '' {
		ctx.res.header.set_custom('X-Request-ID', request_id) or { panic(err) }
	}
	return ctx
}

fn test_access_log_line_carries_method_path_status_bytes() {
	// `start_ns` is zero, so latency is the unknown marker -1; the shape is
	// what this pins, and the latency test below pins the arithmetic.
	ctx := log_ctx(.get, '/page', 200, 'page', 0, '')
	assert format_access_log(AccessLogOptions{}, &ctx) == '{"method":"GET","path":"/page","status":200,"bytes":4,"latency_ms":-1,"request_id":""}'
}

fn test_access_log_latency_is_end_minus_start() {
	// The one assertion that touches the real clock: a stamp taken just now
	// must produce a small non-negative latency, never the -1 unknown.
	mut ctx := log_ctx(.get, '/page', 200, 'page', 0, '')
	ctx.access_log_start_ns = i64(time.sys_mono_now())
	line := format_access_log(AccessLogOptions{}, &ctx)
	assert line.contains('"latency_ms":')
	assert !line.contains('"latency_ms":-1')
}

fn test_access_log_line_drops_the_query_string_by_default() {
	// Query strings carry tokens and secrets; they must not reach the log
	// unless the operator asks for them.
	ctx := log_ctx(.get, '/search?q=secret&page=2', 200, 'ok', 0, '')
	assert format_access_log(AccessLogOptions{}, &ctx) == '{"method":"GET","path":"/search","status":200,"bytes":2,"latency_ms":-1,"request_id":""}'
}

fn test_access_log_line_keeps_the_query_string_when_asked() {
	ctx := log_ctx(.get, '/search?q=v', 200, 'ok', 0, '')
	line := format_access_log(AccessLogOptions{
		include_query: true
	}, &ctx)
	assert line.contains('"path":"/search?q=v"')
}

fn test_access_log_line_escapes_a_hostile_path() {
	// A path containing a quote and a newline must not break the JSON line or
	// smuggle a second line into the log.
	ctx := log_ctx(.get, '/x"y\nz', 404, '', 0, '')
	line := format_access_log(AccessLogOptions{}, &ctx)
	assert line == '{"method":"GET","path":"/x\\"y\\nz","status":404,"bytes":0,"latency_ms":-1,"request_id":""}'
	assert !line.contains('\n')
}

fn test_access_log_line_carries_the_request_id() {
	ctx := log_ctx(.post, '/api', 201, 'created', 0, 'req-42')
	line := format_access_log(AccessLogOptions{}, &ctx)
	assert line.contains('"request_id":"req-42"')
	assert line.contains('"status":201')
}

fn test_access_log_line_reads_the_configured_request_id_header() {
	// request_id lets the header be renamed; the log has to follow it.
	mut ctx := log_ctx(.get, '/api', 200, 'ok', 0, 'req-42')
	ctx.res.header.set_custom('X-Trace-ID', 'trace-7') or { panic(err) }
	line := format_access_log(AccessLogOptions{
		request_id_header: 'X-Trace-ID'
	}, &ctx)
	assert line.contains('"request_id":"trace-7"')
}

fn test_access_log_line_replaces_bytes_that_are_not_utf8() {
	// A raw 0xff in the request line survives parsing. JSON is UTF-8, so a
	// byte outside any valid sequence becomes U+FFFD; valid characters stay.
	ctx := log_ctx(.get, '/a\xffb/\xc3\xa9/\xe2\x82', 200, '', 0, 'id\x80')
	line := format_access_log(AccessLogOptions{}, &ctx)
	assert line == '{"method":"GET","path":"/a\\ufffdb/\xc3\xa9/\\ufffd\\ufffd","status":200,"bytes":0,"latency_ms":-1,"request_id":"id\\ufffd"}'
	assert utf8.validate_str(line)
}

fn test_access_log_line_counts_the_bytes_of_a_file_response() {
	// A file response leaves the body empty and sends Content-Length only.
	mut ctx := log_ctx(.get, '/download', 200, '', 0, '')
	ctx.return_type = .file
	ctx.res.header.set(.content_length, '3000000000')
	line := format_access_log(AccessLogOptions{}, &ctx)
	assert line.contains('"bytes":3000000000')
}

fn test_access_log_pair_lets_the_request_through() {
	// The pair must not answer or stop the chain: the handler still runs and
	// its body and status reach the client. What the finish half prints goes
	// to stdout, which this test does not capture; the format tests above own
	// the bytes.
	log := access_log[LogContext]()
	mut app := LogApp{}
	app.use(log.stamp())
	app.use(log.finish())
	ctx := render_request[LogApp, LogContext](mut app, http.Request{
		method: .get
		url:    '/page'
	}) or { panic(err) }
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'page'
	assert ctx.access_log_start_ns > 0
}

fn test_access_log_logs_the_size_of_a_served_file() {
	path := os.join_path(os.vtmp_dir(), 'veb_access_log_${os.getpid()}.txt')
	os.write_file(path, 'x'.repeat(30)) or { panic(err) }
	defer {
		os.rm(path) or {}
	}
	mut sink := &LogSink{}
	log := AccessLog[LogContext]{
		write: sink.writer()
	}
	mut app := LogApp{
		file_path: path
	}
	app.use(log.stamp())
	app.use(log.finish())
	ctx := render_request[LogApp, LogContext](mut app, http.Request{
		method: .get
		url:    '/download'
	}) or { panic(err) }
	assert ctx.return_type == .file
	assert sink.lines.len == 1
	assert sink.lines[0].contains('"path":"/download","status":200,"bytes":30,')
}

fn test_access_log_pair_built_in_a_helper_keeps_its_options() {
	// Setting the app up in a helper function is the usual shape; the halves
	// must not reach back into that helper's finished frame.
	mut sink := &LogSink{}
	mut app := LogApp{}
	use_access_log_with_query(mut app, sink)
	render_request[LogApp, LogContext](mut app, http.Request{
		method: .get
		url:    '/page?token=x'
	}) or { panic(err) }
	assert sink.lines.len == 1
	assert sink.lines[0].contains('"path":"/page?token=x"')
}

fn test_access_log_finish_keeps_the_options_it_was_built_with() {
	// The finish half copies what it needs when it is built: replacing the
	// value it came from afterwards must change nothing.
	mut sink := &LogSink{}
	mut other := &LogSink{}
	mut log := AccessLog[LogContext]{
		options: AccessLogOptions{
			include_query: true
		}
		write:   sink.writer()
	}
	mut app := LogApp{}
	app.use(log.stamp())
	app.use(log.finish())
	log = AccessLog[LogContext]{
		write: other.writer()
	}
	render_request[LogApp, LogContext](mut app, http.Request{
		method: .get
		url:    '/page?token=x'
	}) or { panic(err) }
	assert other.lines.len == 0
	assert sink.lines.len == 1
	assert sink.lines[0].contains('"path":"/page?token=x"')
}

struct ActivityContext {
	Context
}

@[heap]
struct ActivityApp {
	Middleware[ActivityContext]
	StaticHandler
	Controller
mut:
	begins int
	ends   int
	active int
}

fn (mut app ActivityApp) before_handle_request(_req http.Request) {
	assert app.active == 0
	app.active++
	app.begins++
}

fn (mut app ActivityApp) after_handle_request(_req http.Request) {
	assert app.active == 1
	app.active--
	app.ends++
}

@['/ok'; get]
fn (mut app ActivityApp) ok(mut ctx ActivityContext) Result {
	assert app.active == 1
	return ctx.text('ok')
}

@['/panic'; get]
fn (mut app ActivityApp) fail(mut ctx ActivityContext) Result {
	ctx.text('partial')
	panic('activity hook recovery fixture')
}

struct ActivityController {}

fn (app &ActivityController) index(mut ctx ActivityContext) Result {
	return ctx.text('controller')
}

fn activity_request(mut app ActivityApp, req http.Request, ssl bool) ?&Context {
	routes := generate_routes[ActivityApp, ActivityContext](app) or { panic(err) }
	controllers := check_duplicate_routes_in_controllers[ActivityApp](app, routes) or { panic(err) }
	if ssl {
		return handle_ssl_request[ActivityApp, ActivityContext](req, &SslRequestParams{ global_app: app, routes: &routes, controllers_sorted: controllers }, none)
	}
	return handle_request_and_route[ActivityApp, ActivityContext](mut app, req, 0, RequestParams{ routes: &routes, controllers_sorted: controllers })
}

const fixture_activity_ssl_modes = [false, true]!

fn test_activity_hooks_balance_native_static_404_405_and_refusing_middleware() {
	for ssl in fixture_activity_ssl_modes {
		mut app := &ActivityApp{}
		mut controller := &ActivityController{}
		app.register_controller[ActivityController, ActivityContext]('/controller', mut controller) or { panic(err) }
		app.use(
			handler: fn (mut ctx ActivityContext) bool {
				if ctx.req.url == '/refused' {
					ctx.text('refused')
					return false
				}
				return true
			}
		)
		root := os.join_path(os.temp_dir(), 'veb-activity-${os.getpid()}-${ssl}')
		os.mkdir_all(root) or { panic(err) }
		defer { os.rmdir_all(root) or {} }
		os.write_file(os.join_path(root, 'file.txt'), 'static') or { panic(err) }
		app.mount_static_folder_at(root, '/assets') or { panic(err) }
		statuses := [200, 404, 405, 200, 200, 500, 200]
		for i, path in ['/ok', '/missing', '/ok', '/refused', '/assets/file.txt', '/panic',
			'/controller'] {
			ctx := activity_request(mut app, http.Request{ method: if i == 2 { .post } else { .get }, url: path }, ssl) or { panic('no context for ${path}') }
			assert ctx.res.status_code == statuses[i], '${path}: ${ctx.res.status_code}'
			assert app.active == 0
			assert app.begins == i + 1
			assert app.ends == i + 1
		}
	}
}

fn test_activity_hooks_balance_when_form_parsing_fails_before_routing() {
	for ssl in fixture_activity_ssl_modes {
		mut app := &ActivityApp{}
		ctx := activity_request(mut app, http.Request{
			method: .post
			url:    '/ok'
			header: http.new_header_from_map({
				http.CommonHeader.content_type: 'application/json'
			})
			data:   '{'
		}, ssl) or {
			assert ssl
			assert app.begins == 1 && app.ends == 1 && app.active == 0
			continue
		}
		assert !ssl
		assert ctx.res.status_code == 400
		assert app.begins == 1 && app.ends == 1 && app.active == 0
	}
}

const fixture_static_encoding_names = ['gzip', 'zstd']!
const fixture_static_methods = [http.Method.get, .head]!

fn test_static_compression_with_unavailable_cache_directory() ! {
	root := os.join_path(os.vtmp_dir(), 'veb_cache_unavailable_${os.getpid()}')
	os.mkdir_all(root)!
	previous_cache_home := os.getenv_opt('XDG_CACHE_HOME')
	defer {
		if value := previous_cache_home {
			os.setenv('XDG_CACHE_HOME', value, true)
		} else {
			os.unsetenv('XDG_CACHE_HOME')
		}
		os.rmdir_all(root) or {}
	}
	// A regular file blocks directory creation, including when tests run as root.
	blocked := os.join_path(root, 'blocked')
	os.write_file(blocked, 'not a directory')!
	os.setenv('XDG_CACHE_HOME', os.join_path(blocked, 'cache'), true)
	path := os.join_path(root, 'content.txt')
	body := 'serve this response without a disk cache '.repeat(100)
	os.write_file(path, body)!
	for encoding in fixture_static_encoding_names {
		for method in fixture_static_methods {
			mut ctx := Context{
				enable_static_compression:   true
				static_compression_max_size: body.len + 1
			}
			ctx.req.method = method
			ctx.req.header.set(.accept_encoding, encoding)
			ctx.send_file('text/plain', path)
			assert ctx.res.status_code == 200
			assert (ctx.res.header.get(.content_encoding) or { '' }) == encoding
			assert (ctx.res.header.get(.vary) or { '' }) == 'Accept-Encoding'
			assert ctx.already_compressed
			assert ctx.return_type == .normal
			assert (ctx.res.header.get(.content_length) or { '' }).int() > 0
			if method == .head {
				assert ctx.res.body == ''
			} else {
				decoded := if encoding == 'gzip' {
					gzip.decompress(ctx.res.body.bytes())!
				} else {
					zstd.decompress(ctx.res.body.bytes())!
				}
				assert decoded.bytestr() == body
				assert (ctx.res.header.get(.content_length) or { '' }) == ctx.res.body.len.str()
			}
		}
	}
	assert !os.exists(os.join_path(blocked, 'cache'))
}

const fixture_encoding_refusals = ['gzip;q=0, zstd;q=0', 'gzip;\tq=0, zstd;q=0']!

fn test_static_sidecars_obey_encoding_offers_and_refusals() {
	root := os.join_path(os.vtmp_dir(), 'veb_encoding_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'content.txt')
	body := 'static content '.repeat(100)
	os.write_file(path, body)!
	os.write_file('${path}.gz', gzip.compress(body.bytes())!.bytestr())!
	os.write_file('${path}.zst', zstd.compress(body.bytes())!.bytestr())!
	offers := {
		'':                          ''
		'gzip;q=0':                  ''
		'gzip;\tq=0':                ''
		'gzip;q=0, zstd;q=0':        ''
		'*;q=0':                     ''
		'GZIP':                      'gzip'
		'ZSTD':                      'zstd'
		'*':                         'zstd'
		'gzip;q=0, *;q=1':           'zstd'
		'zstd;q=0, gzip;q=1':        'gzip'
		'*;q=1, zstd;q=0, gzip;q=0': ''
	}
	for offer, expected in offers {
		mut ctx := Context{
			enable_static_compression:   true
			static_compression_max_size: 0
		}
		ctx.req.header.set(.accept_encoding, offer)
		ctx.send_file('text/plain', path)
		assert (ctx.res.header.get(.content_encoding) or { '' }) == expected, offer
		ext := match expected {
			'gzip' { '.gz' }
			'zstd' { '.zst' }
			else { '' }
		}
		assert ctx.return_type == .file
		assert ctx.return_file == '${path}${ext}', offer
		assert ctx.already_compressed == (expected != '')
	}
	for refusal in fixture_encoding_refusals {
		mut ctx := Context{
			enable_static_compression:   true
			static_compression_max_size: 0
		}
		ctx.req.header.add(.accept_encoding, '*')
		ctx.req.header.add(.accept_encoding, refusal)
		ctx.send_file('text/plain', path)
		assert !ctx.res.header.contains(.content_encoding)
		assert ctx.return_type == .file
		assert ctx.return_file == path
		assert !ctx.already_compressed
	}
}

const fixture_cache_encodings = [ContentEncoding.gzip, .zstd]!

fn test_static_cache_replacement_preserves_open_readers() ! {
	root := os.join_path(os.vtmp_dir(), 'veb_cache_atomic_${os.getpid()}')
	os.mkdir_all(root)!
	previous_cache_home := os.getenv_opt('XDG_CACHE_HOME')
	os.setenv('XDG_CACHE_HOME', os.join_path(root, 'cache'), true)
	defer {
		if value := previous_cache_home {
			os.setenv('XDG_CACHE_HOME', value, true)
		} else {
			os.unsetenv('XDG_CACHE_HOME')
		}
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'content.txt')
	original := 'first response '.repeat(100)
	replacement := 'replacement response '.repeat(100)
	os.write_file(path, original)!
	for encoding in fixture_cache_encodings {
		mut first := Context{}
		first.serve_compressed_static('text/plain', path, original, encoding) or {
			panic('compression failed')
		}
		assert first.return_type == .file
		original_bytes := os.read_bytes(first.return_file)!
		mut reader := os.open(first.return_file)!
		defer { reader.close() }
		mut next := Context{}
		next.serve_compressed_static('text/plain', path, replacement, encoding) or {
			panic('compression failed')
		}
		// An in-flight response must retain the complete representation it opened.
		assert reader.read_bytes(original_bytes.len) == original_bytes
		compressed := if next.return_type == .file {
			os.read_bytes(next.return_file)!
		} else {
			next.res.body.bytes()
		}
		body := match encoding {
			.gzip { gzip.decompress(compressed)! }
			.zstd { zstd.decompress(compressed)! }
		}
		assert body.bytestr() == replacement
		assert (next.res.header.get(.content_length) or { '' }) == compressed.len.str()
		// Temporary files must be removed after either publication or fallback.
		assert os.ls(os.dir(first.return_file))!.all(!it.ends_with('.tmp'))
	}
}

fn test_static_cache_publishes_binary_bytes_verbatim() ! {
	root := os.join_path(os.vtmp_dir(), 'veb_cache_binary_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'content.gz')
	data := [u8(0x00), 0x0a, 0x0d, 0x0a, 0xff]
	write_static_compression_cache(path, data)!
	assert os.read_bytes(path)! == data
}

fn source_version_response(path string, encoding string) !&Context {
	mut ctx := &Context{
		enable_static_compression:   true
		static_compression_max_size: 100_000
	}
	ctx.req.header.set(.accept_encoding, encoding)
	ctx.send_file('text/plain', path)
	assert ctx.return_type == .file
	assert (ctx.res.header.get(.content_encoding) or { '' }) == encoding
	return ctx
}

fn source_version_body(ctx &Context, encoding string) !string {
	compressed := os.read_bytes(ctx.return_file)!
	decoded := if encoding == 'gzip' {
		gzip.decompress(compressed)!
	} else {
		zstd.decompress(compressed)!
	}
	assert (ctx.res.header.get(.content_length) or { '' }) == compressed.len.str()
	return decoded.bytestr()
}

fn test_static_cache_tracks_source_mtime_and_size() ! {
	root := os.join_path(os.vtmp_dir(), 'veb_cache_version_${os.getpid()}')
	os.mkdir_all(root)!
	previous_cache_home := os.getenv_opt('XDG_CACHE_HOME')
	os.setenv('XDG_CACHE_HOME', os.join_path(root, 'cache'), true)
	defer {
		if value := previous_cache_home {
			os.setenv('XDG_CACHE_HOME', value, true)
		} else {
			os.unsetenv('XDG_CACHE_HOME')
		}
		os.rmdir_all(root) or {}
	}
	for encoding in fixture_static_encoding_names {
		path := os.join_path(root, '${encoding}.txt')
		original := 'original '.repeat(100)
		restored := 'restored '.repeat(100)
		mtime := i64(1_700_000_000)
		os.write_file(path, original)!
		os.utime(path, mtime, mtime)!
		first := source_version_response(path, encoding)!
		assert source_version_body(first, encoding)! == original
		warm := source_version_response(path, encoding)!
		assert warm.return_file == first.return_file

		cache_base := static_compression_cache_path(path, '')
		// Restoring an older version must invalidate the newer compressed cache.
		os.write_file(path, restored)!
		os.utime(path, mtime - 100, mtime - 100)!
		// A request that read the original bytes finishes after the restore.
		mut delayed := Context{}
		coding := if encoding == 'gzip' { ContentEncoding.gzip } else { ContentEncoding.zstd }
		delayed.serve_compressed_static('text/plain', cache_base, original, coding) or {
			panic('compression failed')
		}
		assert delayed.return_type != .file || delayed.return_file == first.return_file
		rollback := source_version_response(path, encoding)!
		assert source_version_body(rollback, encoding)! == restored
		assert rollback.return_file != first.return_file

		// Size changes also invalidate the cache when the timestamp is preserved.
		resized := restored + 'additional content'
		os.write_file(path, resized)!
		os.utime(path, mtime - 100, mtime - 100)!
		larger := source_version_response(path, encoding)!
		assert source_version_body(larger, encoding)! == resized
		assert larger.return_file != rollback.return_file
	}
}

fn test_sse_frame_single_line() {
	assert livereload_sse_frame('change', 'css') == 'event: change\ndata: css\n\n'
}

fn test_sse_frame_gives_each_line_its_own_data_field() {
	frame := livereload_sse_frame('status', 'failed\nfirst error\r\nsecond error')
	assert frame == 'event: status\ndata: failed\ndata: first error\ndata: second error\n\n'
}

fn test_status_state_is_the_first_line() {
	assert livereload_status_state('building\n') == 'building'
	assert livereload_status_state('failed\nsome.v:1:1: error: oops') == 'failed'
	assert livereload_status_state('ok') == 'ok'
	assert livereload_status_state('') == ''
}

fn test_change_kind() {
	assert livereload_change_kind('static/css/main.css') == 'css'
	assert livereload_change_kind('static/css/MAIN.CSS') == 'css'
	assert livereload_change_kind('static/js/app.js') == 'full'
	assert livereload_change_kind('static/img/logo.png') == 'full'
}

fn test_script_tag_carries_the_client_settings() {
	tag := livereload_script_tag('POST')
	assert tag.starts_with('<script src="/veb_livereload/${veb_livereload_server_start}/script.js"')
	assert tag.contains(' data-veb-livereload ')
	assert tag.contains('data-started="${veb_livereload_server_start}"')
	assert tag.contains('data-method="POST"')
	assert tag.contains('data-retry-max="${veb_livereload_retry_max_ms}"')
	assert tag.contains('data-toast="${veb_livereload_toast}"')
}

fn test_stream_head_sends_hello_and_no_retry_field() {
	head := livereload_stream_head()
	assert head.starts_with('HTTP/1.1 200 OK\r\n')
	assert head.contains('Content-Type: text/event-stream\r\n')
	assert head.contains('Cache-Control: no-cache\r\n')
	assert head.ends_with('\r\n\r\nevent: hello\ndata: ${veb_livereload_server_start}\n\n')
	assert !head.contains('retry:')
}

fn test_scripts() {
	assert livereload_script().contains('new EventSource(')
	polling := livereload_polling_script()
	assert polling.contains('setInterval(veb_livereload_checker_fn, ${veb_livereload_poll_ms}')
	assert polling.contains('"${veb_livereload_server_start}"')
}
