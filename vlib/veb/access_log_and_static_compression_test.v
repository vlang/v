// One JSON line per response, and nothing else changes.
//
// An access log answers "what did the server do" after the fact: method,
// path, status, bytes, latency and request id, as JSON, on stdout, where
// collectors expect it. The format is a pure function of the finished
// context, so every field is asserted without a server, a clock or stdout;
// render tests then prove the pair lets the request through untouched and
// logs what the client really got.
module veb

import compress.gzip
import compress.zstd
import encoding.utf8
import net.http
import os
import time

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

fn test_activity_hooks_balance_native_static_404_405_and_refusing_middleware() {
	for ssl in [false, true] {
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
	for ssl in [false, true] {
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
	for encoding in ['gzip', 'zstd'] {
		for method in [http.Method.get, .head] {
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
	for refusal in ['gzip;q=0, zstd;q=0', 'gzip;\tq=0, zstd;q=0'] {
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
	for encoding in [ContentEncoding.gzip, .zstd] {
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
	for encoding in ['gzip', 'zstd'] {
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
