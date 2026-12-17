module veb

import compress.gzip
import net.http
import net.urllib
import os

struct StaticMiddlewareContext {
	Context
}

@[heap]
struct StaticMiddlewareApp {
	StaticHandler
	Middleware[StaticMiddlewareContext]
}

@['/hello'; get]
fn (app &StaticMiddlewareApp) hello(mut ctx StaticMiddlewareContext) Result {
	return ctx.text('hello')
}

fn static_middleware_before(mut ctx StaticMiddlewareContext) bool {
	if ctx.query['block'] == '1' {
		ctx.text('blocked')
		return false
	}
	ctx.res.header.add_custom('X-Before', '1') or { panic(err) }
	return true
}

fn static_middleware_after(mut ctx StaticMiddlewareContext) bool {
	ctx.res.header.add_custom('X-After', '1') or { panic(err) }
	return true
}

fn static_middleware_handle(path string) &Context {
	mut app := &StaticMiddlewareApp{}
	app.handle_static(os.join_path(os.dir(@FILE), 'tests', 'testdata', 'sub_folder'), true) or {
		panic(err)
	}
	app.use(handler: static_middleware_before)
	app.use(handler: static_middleware_after, after: true)
	routes := generate_routes[StaticMiddlewareApp, StaticMiddlewareContext](app) or { panic(err) }
	return handle_request_and_route[StaticMiddlewareApp, StaticMiddlewareContext](mut app,
		http.Request{
			method: .get
			url:    path
			header: http.new_header_from_map({
				http.CommonHeader.host: 'localhost'
			})
		}, 0, RequestParams{ routes: &routes })
}

fn test_static_middleware_runs_for_routes() {
	completed := static_middleware_handle('/hello')
	assert completed.res.body == 'hello'
	assert completed.res.header.get_custom('X-Before') or { '' } == '1'
	assert completed.res.header.get_custom('X-After') or { '' } == '1'
}

fn test_static_middleware_runs_for_static_files() {
	completed := static_middleware_handle('/sub.txt')
	assert completed.return_type == .file
	assert completed.res.header.get_custom('X-Before') or { '' } == '1'
	assert completed.res.header.get_custom('X-After') or { '' } == '1'
	// A middleware that only adds headers must get the file representation back.
	assert completed.res.header.get(.content_length) or { '' } == '3'
	assert completed.res.header.get(.content_type) or { '' } == 'text/plain'
}

fn test_static_middleware_refusal_blocks_static_files() {
	completed := static_middleware_handle('/sub.txt?block=1')
	assert completed.return_type != .file
	assert completed.res.body == 'blocked'
	assert completed.res.header.get_custom('X-After') or { '' } == ''
}

struct ReplaceStaticContext {
	Context
}

@[heap]
struct ReplaceStaticApp {
	StaticHandler
	Middleware[ReplaceStaticContext]
}

// replace_static_after sends an alternate response for every request,
// including static files: the pending file transfer must be cancelled.
fn replace_static_after(mut ctx ReplaceStaticContext) bool {
	ctx.res.set_status(.forbidden)
	ctx.text('blocked')
	return false
}

fn test_static_middleware_after_replacement_emits_only_the_replacement() {
	// `index.htm` serves as text/html so a stale file mime would show: the
	// replacement must be text/plain with its own length, and the raw bytes
	// must not contain the file representation at all.
	mut app := &ReplaceStaticApp{}
	app.handle_static(os.join_path(os.dir(@FILE), 'tests', 'testdata', 'sub_folder'), true) or {
		panic(err)
	}
	app.use(handler: replace_static_after, after: true)
	out := handle_raw[ReplaceStaticApp, ReplaceStaticContext](mut app,
		'GET /index.htm HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n'.bytes()).bytestr()
	resp := http.parse_response(out) or { panic(err) }
	assert resp.status_code == int(http.Status.forbidden)
	assert resp.body == 'blocked'
	assert resp.header.get(.content_length) or { '' } == 'blocked'.len.str()
	assert resp.header.get(.content_type) or { '' } == 'text/plain'
	assert !out.contains('htm')
}

struct FileReplaceContext {
	Context
}

@[heap]
struct FileReplaceApp {
	StaticHandler
	Middleware[FileReplaceContext]
}

@['/hello'; get]
fn (app &FileReplaceApp) hello(mut ctx FileReplaceContext) Result {
	return ctx.text('hello')
}

// file_replace_after replaces whatever the handler sent (static file or
// dynamic text) with a different static file. The replacement must carry
// its own representation headers: the live server emits headers via
// `write_to` and then streams `return_file` separately, so a stale
// Content-Length would frame the wrong body on the wire.
fn file_replace_after(mut ctx FileReplaceContext) bool {
	ctx.file(os.join_path(os.dir(@FILE), 'tests', 'testdata', 'root.txt'))
	return false
}

fn file_replace_handle(path string, extra_headers map[http.CommonHeader]string) &Context {
	return file_replace_handle_method(.get, path, extra_headers)
}

fn file_replace_handle_method(method http.Method, path string, extra_headers map[http.CommonHeader]string) &Context {
	mut app := &FileReplaceApp{}
	app.handle_static(os.join_path(os.dir(@FILE), 'tests', 'testdata', 'sub_folder'), true) or {
		panic(err)
	}
	app.use(handler: file_replace_after, after: true)
	routes := generate_routes[FileReplaceApp, FileReplaceContext](app) or { panic(err) }
	mut header := http.new_header_from_map({
		http.CommonHeader.host: 'localhost'
	})
	for key, value in extra_headers {
		header.set(key, value)
	}
	return handle_request_and_route[FileReplaceApp, FileReplaceContext](mut app,
		http.Request{
			method: method
			url:    path
			header: header
		}, 0, RequestParams{ routes: &routes })
}

// live_wire_response reassembles the bytes the live fasthttp server emits:
// the serialized headers plus the streamed file. Unlike `handle_raw` (which
// rereads the file and recomputes Content-Length), this preserves a wrong
// length so the regression actually fails on the framing bug.
fn live_wire_response(completed &Context) (string, http.Response) {
	mut head := []u8{}
	completed.res.write_to(mut head)
	head_str := head.bytestr()
	body := if completed.return_type == .file {
		os.read_file(completed.return_file) or { panic(err) }
	} else {
		completed.res.body
	}
	wire := head_str + body
	return wire, http.parse_response(wire) or { panic(err) }
}

fn test_static_middleware_file_to_file_keeps_replacement_headers() {
	// `/sub.txt` is the 3-byte static file `sub`; the after handler
	// replaces it with the 4-byte `root.txt`.
	completed := file_replace_handle('/sub.txt', {})
	want_file := os.join_path(os.dir(@FILE), 'tests', 'testdata', 'root.txt')
	assert completed.return_type == .file
	assert completed.return_file == want_file
	assert completed.res.body == ''
	assert completed.res.header.get(.content_length) or { '' } == '4'
	assert completed.res.header.get(.content_type) or { '' } == 'text/plain'
	assert (completed.res.header.get(.etag) or { '' }) != ''
	wire, resp := live_wire_response(completed)
	assert resp.status_code == int(http.Status.ok)
	assert resp.body == 'root'
	assert resp.header.get(.content_length) or { '' } == '4'
	assert !wire.contains('sub') || wire.contains('root')
	assert wire.ends_with('root')
}

fn test_static_middleware_text_to_file_keeps_replacement_headers() {
	// `/hello` answers the 5-byte text `hello`; the after handler replaces
	// it with the 4-byte `root.txt` file.
	completed := file_replace_handle('/hello', {})
	want_file := os.join_path(os.dir(@FILE), 'tests', 'testdata', 'root.txt')
	assert completed.return_type == .file
	assert completed.return_file == want_file
	assert completed.res.body == ''
	assert completed.res.header.get(.content_length) or { '' } == '4'
	wire, resp := live_wire_response(completed)
	assert resp.status_code == int(http.Status.ok)
	assert resp.body == 'root'
	assert resp.header.get(.content_length) or { '' } == '4'
	assert !wire.contains('hello')
}

fn test_static_middleware_file_to_compressed_file_keeps_encoding_and_length() {
	// A precompressed `.gz` sidecar replacement must keep its
	// Content-Encoding and the compressed length, not a zero length with
	// the encoding stripped.
	dir := os.join_path(os.temp_dir(), 'veb_file_replace_gzip')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	orig := os.join_path(dir, 'orig.txt')
	repl := os.join_path(dir, 'repl.txt')
	os.write_file(orig, 'sub') or { panic(err) }
	repl_contents := 'replacement contents'
	os.write_file(repl, repl_contents) or { panic(err) }
	compressed := gzip.compress(repl_contents.bytes()) or { panic(err) }
	os.write_file(repl + '.gz', compressed.bytestr()) or { panic(err) }

	mut req := http.Request{
		method: .get
		url:    '/orig.txt'
		header: http.new_header_from_map({
			http.CommonHeader.host:            'localhost'
			http.CommonHeader.accept_encoding: 'gzip'
		})
	}
	mut ctx := &Context{
		req:                         req
		enable_static_gzip:          true
		static_compression_max_size: 1048576
	}
	ctx.send_file('text/plain', orig)
	assert ctx.return_type == .file
	ctx.done = false
	ctx.send_file('text/plain', repl)
	assert ctx.return_type == .file
	assert ctx.return_file == repl + '.gz'
	assert ctx.res.header.get(.content_encoding) or { '' } == 'gzip'
	assert ctx.res.header.get(.vary) or { '' } == 'Accept-Encoding'
	gz_len := os.file_size(repl + '.gz')
	assert (ctx.res.header.get(.content_length) or { '' }) == gz_len.str()
	assert ctx.res.header.get(.content_length) or { '' } != '0'
	// The live wire is headers plus the streamed gzip bytes: Content-Length
	// must match those bytes so the client does not truncate or over-read.
	mut head := []u8{}
	ctx.res.write_to(mut head)
	head_str := head.bytestr()
	assert head_str.contains('Content-Encoding: gzip')
	assert head_str.contains('Content-Length: ${gz_len}')
	raw_gz := os.read_bytes(repl + '.gz') or { panic(err) }
	mut wire := head.clone()
	wire << raw_gz
	assert wire.len == head.len + raw_gz.len
}

fn static_middleware_head_handle(path string, extra_headers map[http.CommonHeader]string) &Context {
	mut app := &StaticMiddlewareApp{}
	app.handle_static(os.join_path(os.dir(@FILE), 'tests', 'testdata', 'sub_folder'), true) or {
		panic(err)
	}
	app.use(handler: static_middleware_before)
	app.use(handler: static_middleware_after, after: true)
	routes := generate_routes[StaticMiddlewareApp, StaticMiddlewareContext](app) or { panic(err) }
	mut header := http.new_header_from_map({
		http.CommonHeader.host: 'localhost'
	})
	for key, value in extra_headers {
		header.set(key, value)
	}
	return handle_request_and_route[StaticMiddlewareApp, StaticMiddlewareContext](mut app,
		http.Request{
			method: .head
			url:    path
			header: header
		}, 0, RequestParams{ routes: &routes })
}

fn replace_static_head_handle(path string) &Context {
	mut app := &ReplaceStaticApp{}
	app.handle_static(os.join_path(os.dir(@FILE), 'tests', 'testdata', 'sub_folder'), true) or {
		panic(err)
	}
	app.use(handler: replace_static_after, after: true)
	routes := generate_routes[ReplaceStaticApp, ReplaceStaticContext](app) or { panic(err) }
	return handle_request_and_route[ReplaceStaticApp, ReplaceStaticContext](mut app,
		http.Request{
			method: .head
			url:    path
			header: http.new_header_from_map({
				http.CommonHeader.host: 'localhost'
			})
		}, 0, RequestParams{ routes: &routes })
}

fn test_static_middleware_head_static_is_headers_only() {
	// A plain static HEAD response carries headers but arms no file
	// transfer and stores no body, so the live server emits no payload.
	completed := static_middleware_head_handle('/sub.txt', {})
	assert completed.res.status_code == int(http.Status.ok)
	assert completed.return_type == .normal
	assert completed.return_file == ''
	assert completed.res.body == ''
	assert completed.res.header.get(.content_length) or { '' } == '3'
	assert completed.res.header.get(.content_type) or { '' } == 'text/plain'
	assert completed.res.header.get_custom('X-Before') or { '' } == '1'
	assert completed.res.header.get_custom('X-After') or { '' } == '1'

	mut app := &StaticMiddlewareApp{}
	app.handle_static(os.join_path(os.dir(@FILE), 'tests', 'testdata', 'sub_folder'), true) or {
		panic(err)
	}
	app.use(handler: static_middleware_before)
	app.use(handler: static_middleware_after, after: true)
	out := handle_raw[StaticMiddlewareApp, StaticMiddlewareContext](mut app,
		'HEAD /sub.txt HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n'.bytes()).bytestr()
	resp := http.parse_response(out) or { panic(err) }
	assert resp.status_code == int(http.Status.ok)
	assert resp.body == ''
	assert resp.header.get(.content_length) or { '' } == '3'
}

fn test_static_middleware_head_to_text_replacement_emits_no_payload() {
	// The after-middleware replaces the headers-only static HEAD response
	// with 403 + text: the stale file headers must be gone and the new body
	// must not reach the wire, while Content-Length advertises it.
	completed := replace_static_head_handle('/sub.txt')
	assert completed.res.status_code == int(http.Status.forbidden)
	assert completed.return_type == .normal
	assert completed.return_file == ''
	assert completed.res.body == ''
	assert completed.res.header.get(.content_length) or { '' } == 'blocked'.len.str()
	assert completed.res.header.get(.content_type) or { '' } == 'text/plain'
	assert !completed.res.header.contains(.content_encoding)

	mut app := &ReplaceStaticApp{}
	app.handle_static(os.join_path(os.dir(@FILE), 'tests', 'testdata', 'sub_folder'), true) or {
		panic(err)
	}
	app.use(handler: replace_static_after, after: true)
	out := handle_raw[ReplaceStaticApp, ReplaceStaticContext](mut app,
		'HEAD /index.htm HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n'.bytes()).bytestr()
	resp := http.parse_response(out) or { panic(err) }
	assert resp.status_code == int(http.Status.forbidden)
	assert resp.body == ''
	assert resp.header.get(.content_length) or { '' } == 'blocked'.len.str()
	assert resp.header.get(.content_type) or { '' } == 'text/plain'
	assert !out.contains('htm')
}

fn test_static_middleware_head_file_to_file_has_no_payload() {
	// Replacing a static HEAD with another file keeps the new file headers
	// but arms nothing and stores no body.
	completed := file_replace_handle_method(.head, '/sub.txt', {})
	want_len := os.file_size(os.join_path(os.dir(@FILE), 'tests', 'testdata', 'root.txt'))
	assert completed.res.status_code == int(http.Status.ok)
	assert completed.return_type == .normal
	assert completed.return_file == ''
	assert completed.res.body == ''
	assert completed.res.header.get(.content_length) or { '' } == want_len.str()
	assert completed.res.header.get(.content_type) or { '' } == 'text/plain'
	mut head := []u8{}
	completed.res.write_to(mut head)
	assert head.bytestr().contains('Content-Length: ${want_len}')
}

fn test_static_middleware_head_to_text_clears_compressed_headers() {
	// A gzip static HEAD carries Content-Encoding and the compressed length.
	// Replacing it with text must drop the encoding and recompute the length,
	// still without a payload.
	dir := os.join_path(os.temp_dir(), 'veb_head_replace_gzip')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	orig := os.join_path(dir, 'orig.txt')
	repl := os.join_path(dir, 'repl.txt')
	os.write_file(orig, 'sub') or { panic(err) }
	repl_contents := 'replacement contents'
	os.write_file(repl, repl_contents) or { panic(err) }
	compressed := gzip.compress(repl_contents.bytes()) or { panic(err) }
	os.write_file(repl + '.gz', compressed.bytestr()) or { panic(err) }

	mut req := http.Request{
		method: .head
		url:    '/orig.txt'
		header: http.new_header_from_map({
			http.CommonHeader.host:            'localhost'
			http.CommonHeader.accept_encoding: 'gzip'
		})
	}
	mut ctx := &Context{
		req:                         req
		enable_static_gzip:          true
		static_compression_max_size: 1048576
	}
	ctx.send_file('text/plain', orig)
	assert ctx.return_type == .normal
	assert ctx.return_file == ''
	assert ctx.res.body == ''
	assert ctx.res.header.get(.content_encoding) or { '' } == 'gzip'
	ctx.done = false
	ctx.res.set_status(.forbidden)
	ctx.text('blocked')
	assert ctx.res.status_code == int(http.Status.forbidden)
	assert ctx.return_type == .normal
	assert ctx.return_file == ''
	assert ctx.res.body == ''
	assert ctx.res.header.get(.content_length) or { '' } == 'blocked'.len.str()
	assert ctx.res.header.get(.content_type) or { '' } == 'text/plain'
	assert !ctx.res.header.contains(.content_encoding)
}

// head_refuse_before rejects every request with 403 + text, exercising the
// before-middleware short-circuit path that has no superseded response.
fn head_refuse_before(mut ctx StaticMiddlewareContext) bool {
	ctx.res.set_status(.forbidden)
	ctx.text('blocked')
	return false
}

// empty_after replaces any response with 204 No Content.
fn empty_after(mut ctx ReplaceStaticContext) bool {
	ctx.no_content()
	return false
}

// wire_head_and_payload splits raw response bytes at the header terminator.
// A HEAD response must have zero bytes after it; using parse_response would
// hide a smuggled payload behind a HEAD-aware client.
fn wire_head_and_payload(out []u8) (string, []u8) {
	s := out.bytestr()
	idx := s.index('\r\n\r\n') or { panic('missing header terminator') }
	return s[..idx + 4], out[idx + 4..]
}

fn test_static_middleware_head_before_refusal_has_no_body_on_wire() {
	mut app := &StaticMiddlewareApp{}
	app.handle_static(os.join_path(os.dir(@FILE), 'tests', 'testdata', 'sub_folder'), true) or {
		panic(err)
	}
	app.use(handler: head_refuse_before)
	out := handle_raw[StaticMiddlewareApp, StaticMiddlewareContext](mut app,
		'HEAD /sub.txt HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n'.bytes())
	head, payload := wire_head_and_payload(out)
	assert head.contains('403')
	assert head.contains('Content-Length: 7')
	assert payload.len == 0
	assert !out.bytestr().contains('blocked')
}

fn test_static_middleware_head_after_no_content_has_no_length_and_no_body() {
	mut app := &ReplaceStaticApp{}
	app.handle_static(os.join_path(os.dir(@FILE), 'tests', 'testdata', 'sub_folder'), true) or {
		panic(err)
	}
	app.use(handler: empty_after, after: true)
	out := handle_raw[ReplaceStaticApp, ReplaceStaticContext](mut app,
		'HEAD /sub.txt HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n'.bytes())
	head, payload := wire_head_and_payload(out)
	assert head.contains('204')
	assert !head.contains('Content-Length')
	assert payload.len == 0
}

fn test_static_middleware_head_after_no_content_gzip_has_no_length_and_no_body() {
	mut app := &ReplaceStaticApp{}
	app.handle_static(os.join_path(os.dir(@FILE), 'tests', 'testdata', 'sub_folder'), true) or {
		panic(err)
	}
	app.use(handler: empty_after, after: true)
	out := handle_raw[ReplaceStaticApp, ReplaceStaticContext](mut app,
		'HEAD /sub.txt HTTP/1.1\r\nHost: localhost\r\nAccept-Encoding: gzip\r\nConnection: close\r\n\r\n'.bytes())
	head, payload := wire_head_and_payload(out)
	assert head.contains('204')
	assert !head.contains('Content-Length')
	assert payload.len == 0
}

struct HeaderReplaceContext {
	Context
}

@[heap]
struct HeaderReplaceApp {
	Middleware[HeaderReplaceContext]
}

@['/hello'; get]
fn (app &HeaderReplaceApp) hello(mut ctx HeaderReplaceContext) Result {
	return ctx.text('hello')
}

// headers_replace_after prepares representation headers for its replacement
// before sending it; those headers must survive the superseded handler response.
fn headers_replace_after(mut ctx HeaderReplaceContext) bool {
	ctx.res.header.set(.content_type, 'application/example')
	ctx.res.header.set(.vary, 'Origin')
	ctx.res.header.set(.content_length, '11')
	ctx.text('replacement')
	return false
}

fn test_after_middleware_replacement_keeps_prepared_headers() {
	mut app := &HeaderReplaceApp{}
	app.use(handler: headers_replace_after, after: true)
	routes := generate_routes[HeaderReplaceApp, HeaderReplaceContext](app) or { panic(err) }
	completed := handle_request_and_route[HeaderReplaceApp, HeaderReplaceContext](mut app,
		http.Request{
			method: .get
			url:    '/hello'
			header: http.new_header_from_map({
				http.CommonHeader.host: 'localhost'
			})
		}, 0, RequestParams{ routes: &routes })
	assert completed.res.body == 'replacement'
	assert completed.res.header.get(.content_type) or { '' } == 'application/example'
	assert completed.res.header.get(.vary) or { '' } == 'Origin'
	assert completed.res.header.get(.content_length) or { '' } == '11'

	mut raw_app := &HeaderReplaceApp{}
	raw_app.use(handler: headers_replace_after, after: true)
	out := handle_raw[HeaderReplaceApp, HeaderReplaceContext](mut raw_app,
		'GET /hello HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n'.bytes()).bytestr()
	resp := http.parse_response(out) or { panic(err) }
	assert resp.body == 'replacement'
	assert resp.header.get(.content_type) or { '' } == 'application/example'
	assert resp.header.get(.vary) or { '' } == 'Origin'
	assert resp.header.get(.content_length) or { '' } == '11'
}

struct SameValueHeaderContext {
	Context
}

@[heap]
struct SameValueHeaderApp {
	Middleware[SameValueHeaderContext]
}

@['/preset'; get]
fn (app &SameValueHeaderApp) preset(mut ctx SameValueHeaderContext) Result {
	ctx.res.header.set(.content_type, 'application/example')
	ctx.res.header.set(.vary, 'Origin')
	ctx.res.header.set(.etag, 'W/"preset"')
	return ctx.text('hello')
}

// headers_same_value_after repeats the handler's exact representation values
// before replacing the body: they are explicit writes, not stale leftovers.
fn headers_same_value_after(mut ctx SameValueHeaderContext) bool {
	ctx.res.header.set(.content_type, 'application/example')
	ctx.res.header.set(.vary, 'Origin')
	ctx.res.header.set(.etag, 'W/"preset"')
	ctx.text('replacement')
	return false
}

fn test_after_middleware_replacement_keeps_explicit_same_value_headers() {
	mut app := &SameValueHeaderApp{}
	app.use(handler: headers_same_value_after, after: true)
	routes := generate_routes[SameValueHeaderApp, SameValueHeaderContext](app) or { panic(err) }
	completed := handle_request_and_route[SameValueHeaderApp, SameValueHeaderContext](mut app,
		http.Request{
			method: .get
			url:    '/preset'
			header: http.new_header_from_map({
				http.CommonHeader.host: 'localhost'
			})
		}, 0, RequestParams{ routes: &routes })
	assert completed.res.body == 'replacement'
	assert completed.res.header.get(.content_type) or { '' } == 'application/example'
	assert completed.res.header.get(.vary) or { '' } == 'Origin'
	assert completed.res.header.get(.etag) or { '' } == 'W/"preset"'

	mut raw_app := &SameValueHeaderApp{}
	raw_app.use(handler: headers_same_value_after, after: true)
	out := handle_raw[SameValueHeaderApp, SameValueHeaderContext](mut raw_app,
		'GET /preset HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n'.bytes()).bytestr()
	resp := http.parse_response(out) or { panic(err) }
	assert resp.body == 'replacement'
	assert resp.header.get(.content_type) or { '' } == 'application/example'
	assert resp.header.get(.vary) or { '' } == 'Origin'
	assert resp.header.get(.etag) or { '' } == 'W/"preset"'
}

struct EncodingReplaceContext {
	Context
}

@[heap]
struct EncodingReplaceApp {
	Middleware[EncodingReplaceContext]
}

@['/encoded'; get]
fn (app &EncodingReplaceApp) encoded(mut ctx EncodingReplaceContext) Result {
	ctx.res.header.set(.content_encoding, 'gzip')
	body := gzip.compress('before'.bytes()) or { panic(err) }
	return ctx.text(body.bytestr())
}

// encoding_same_value_after re-declares the encoding the handler already sent
// before replacing the compressed body: an explicit write, not a stale leftover.
fn encoding_same_value_after(mut ctx EncodingReplaceContext) bool {
	ctx.res.header.set(.content_encoding, 'gzip')
	body := gzip.compress('after!'.bytes()) or { panic(err) }
	ctx.text(body.bytestr())
	return false
}

fn test_after_middleware_replacement_keeps_explicit_same_value_content_encoding() {
	mut app := &EncodingReplaceApp{}
	app.use(handler: encoding_same_value_after, after: true)
	routes := generate_routes[EncodingReplaceApp, EncodingReplaceContext](app) or { panic(err) }
	completed := handle_request_and_route[EncodingReplaceApp, EncodingReplaceContext](mut app,
		http.Request{
			method: .get
			url:    '/encoded'
			header: http.new_header_from_map({
				http.CommonHeader.host: 'localhost'
			})
		}, 0, RequestParams{ routes: &routes })
	assert completed.res.header.get(.content_encoding) or { '' } == 'gzip'
	decoded := gzip.decompress(completed.res.body.bytes()) or { panic(err) }
	assert decoded.bytestr() == 'after!'

	mut raw_app := &EncodingReplaceApp{}
	raw_app.use(handler: encoding_same_value_after, after: true)
	out := handle_raw[EncodingReplaceApp, EncodingReplaceContext](mut raw_app,
		'GET /encoded HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n'.bytes()).bytestr()
	resp := http.parse_response(out) or { panic(err) }
	assert resp.header.get(.content_encoding) or { '' } == 'gzip'
	// parse_response decodes the gzip body, so it is already plain text here.
	assert resp.body == 'after!'
}

struct CompressionMetadataContext {
	Context
}

@[heap]
struct CompressionMetadataApp {
	Middleware[CompressionMetadataContext]
}

@['/metadata'; get]
fn (app &CompressionMetadataApp) metadata(mut ctx CompressionMetadataContext) Result {
	ctx.res.header.set(.vary, 'Origin')
	ctx.res.header.set(.etag, '"identity"')
	return ctx.text('compressible body '.repeat(20))
}

fn test_after_middleware_compression_sees_handler_metadata() {
	// The gzip middleware runs after the handler response: it must see the
	// handler's Vary field, ETag and content type.
	mut app := &CompressionMetadataApp{}
	app.use(encode_gzip[CompressionMetadataContext]())
	routes := generate_routes[CompressionMetadataApp, CompressionMetadataContext](app) or {
		panic(err)
	}
	completed := handle_request_and_route[CompressionMetadataApp, CompressionMetadataContext](mut app,
		http.Request{
			method: .get
			url:    '/metadata'
			header: http.new_header_from_map({
				http.CommonHeader.host:            'localhost'
				http.CommonHeader.accept_encoding: 'gzip'
			})
		}, 0, RequestParams{ routes: &routes })
	assert completed.res.header.get(.content_encoding) or { '' } == 'gzip'
	vary := completed.res.header.values(.vary).join(', ')
	assert vary.contains('Origin'), vary
	assert vary.contains('Accept-Encoding'), vary
	assert completed.res.header.get(.etag) or { '' } == 'W/"identity"'
	decoded := gzip.decompress(completed.res.body.bytes()) or { panic(err) }
	assert decoded.bytestr() == 'compressible body '.repeat(20)
}

struct HeaderReadContext {
	Context
mut:
	seen_content_type   string
	seen_content_length string
	seen_etag           string
}

@[heap]
struct HeaderReadApp {
	Middleware[HeaderReadContext]
}

@['/page'; get]
fn (app &HeaderReadApp) page(mut ctx HeaderReadContext) Result {
	ctx.set_header(.etag, '"abc"')
	return ctx.html('<p>hi</p>')
}

// header_read_after records the handler's representation headers, the way
// logging or per-type cache middleware inspects them.
fn header_read_after(mut ctx HeaderReadContext) bool {
	ctx.seen_content_type = ctx.res.header.get(.content_type) or { 'none' }
	ctx.seen_content_length = ctx.res.header.get(.content_length) or { 'none' }
	ctx.seen_etag = ctx.res.header.get(.etag) or { 'none' }
	return true
}

fn test_after_middleware_reads_the_handler_representation_headers() {
	mut app := &HeaderReadApp{}
	app.use(handler: header_read_after, after: true)
	routes := generate_routes[HeaderReadApp, HeaderReadContext](app) or { panic(err) }
	mut ctx := HeaderReadContext{
		req: http.Request{
			method: .get
			url:    '/page'
			header: http.new_header_from_map({
				http.CommonHeader.host: 'localhost'
			})
		}
	}
	url := urllib.parse('/page') or { panic(err) }
	handle_route[HeaderReadApp, HeaderReadContext](mut app, mut ctx, url, 'localhost', &routes)
	assert ctx.seen_content_type == 'text/html'
	assert ctx.seen_content_length == '<p>hi</p>'.len.str()
	assert ctx.seen_etag == '"abc"'
	assert ctx.res.body == '<p>hi</p>'
	assert ctx.res.header.get(.etag) or { '' } == '"abc"'
}

struct HeaderDeleteContext {
	Context
}

@[heap]
struct HeaderDeleteApp {
	Middleware[HeaderDeleteContext]
}

@['/page'; get]
fn (app &HeaderDeleteApp) page(mut ctx HeaderDeleteContext) Result {
	ctx.set_header(.etag, '"abc"')
	ctx.set_header(.last_modified, 'Wed, 21 Oct 2015 07:28:00 GMT')
	ctx.res.header.set(.vary, 'Origin')
	return ctx.html('<p>hi</p>')
}

// header_delete_after strips validators and Vary without sending a
// replacement; the deletions must reach the client.
fn header_delete_after(mut ctx HeaderDeleteContext) bool {
	ctx.res.header.delete(.etag)
	ctx.res.header.delete(.last_modified)
	ctx.res.header.delete(.vary)
	return true
}

fn test_after_middleware_header_deletions_are_kept() {
	mut app := &HeaderDeleteApp{}
	app.use(handler: header_delete_after, after: true)
	routes := generate_routes[HeaderDeleteApp, HeaderDeleteContext](app) or { panic(err) }
	completed := handle_request_and_route[HeaderDeleteApp, HeaderDeleteContext](mut app,
		http.Request{
			method: .get
			url:    '/page'
			header: http.new_header_from_map({
				http.CommonHeader.host: 'localhost'
			})
		}, 0, RequestParams{ routes: &routes })
	assert completed.res.body == '<p>hi</p>'
	assert !completed.res.header.contains(.etag)
	assert !completed.res.header.contains(.last_modified)
	assert !completed.res.header.contains(.vary)
	assert completed.res.header.get(.content_type) or { '' } == 'text/html'

	mut raw_app := &HeaderDeleteApp{}
	raw_app.use(handler: header_delete_after, after: true)
	out := handle_raw[HeaderDeleteApp, HeaderDeleteContext](mut raw_app,
		'GET /page HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n'.bytes()).bytestr()
	resp := http.parse_response(out) or { panic(err) }
	assert resp.body == '<p>hi</p>'
	assert !resp.header.contains(.etag)
	assert !resp.header.contains(.last_modified)
	assert !resp.header.contains(.vary)
}
