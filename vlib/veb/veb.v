// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module veb

import io
import net
import net.http
import net.urllib
import os
import strconv
import strings
import time

// A type which doesn't get filtered inside templates
pub type RawHtml = string

// A dummy structure that returns from routes to indicate that you actually sent something to a user
@[noinit]
pub struct Result {}

// no_result does nothing, but returns `veb.Result`. Only use it when you are sure
// a response will be send over the connection, or in combination with `Context.takeover_conn`
pub fn no_result() Result {
	return Result{}
}

// RouteHandler erases only the receiver and context pointers. The callback generated
// beside each route restores their types before invoking its reflected method.
type RouteHandler = fn (voidptr, voidptr, []string)

struct Route {
	methods         []http.Method
	path            string
	words           []string
	host            string
	parameter_names []string
	parameter_kinds []ParamKind
	handler         RouteHandler = unsafe { nil }
mut:
	middlewares       []RouteMiddleware
	after_middlewares []RouteMiddleware
}

// ParamKind is the declared type of one handler parameter beyond the context,
// recorded so the dispatcher can reject a value that cannot fill it instead
// of coercing it to a zero. Only the types route parameters support are
// distinguished; anything else rides through unchecked.
enum ParamKind {
	string_
	integer
	boolean
	other
}

fn route_path_words(path string) []string {
	if path.len == 0 || path == '/' {
		return []string{}
	}
	return path.split('/').filter(it != '')
}

// Split before decoding when a slash belongs to a parameter. The decoded
// path is already suitable for all other requests, including literal %252F.
fn request_route_words(url &urllib.URL) []string {
	if !url.raw_path.contains('%2F') && !url.raw_path.contains('%2f') {
		return route_path_words(url.path)
	}
	mut words := route_path_words(url.escaped_path())
	for i, word in words {
		words[i] = urllib.path_unescape(word) or { return route_path_words(url.path) }
	}
	return words
}

// Parse and assemble route metadata once, outside controller specializations.
fn insert_route_metadata(mut routes map[string]Route, name string, attrs []string, parameter_names []string, parameter_kinds []ParamKind, handler RouteHandler) ! {
	http_methods, route_path, host := parse_attrs(name, attrs) or {
		return error('error parsing method attributes: ${err}')
	}
	routes[name] = Route{
		methods:         http_methods
		path:            route_path
		words:           route_path_words(route_path)
		host:            host
		parameter_names: parameter_names
		parameter_kinds: parameter_kinds
		handler:         handler
	}
}

// Generate route structs for an app
fn generate_routes[A, X](app &A) !map[string]Route {
	mut routes := map[string]Route{}
	$for method in A.methods {
		$if method.return_type is Result || method.return_type is !Result {
			// The kinds ride alongside the names by index. The request context is
			// passed separately by the dispatcher. It is the only pointer parameter,
			// and it is reflected only when the handler declares it: a handler that
			// relies on the implicit `ctx` starts with its first route parameter.
			mut parameter_names := []string{}
			mut parameter_kinds := []ParamKind{}
			$for param in method.params {
				$if param.typ !is $pointer {
					parameter_names << param.name
					$if param.typ is string {
						parameter_kinds << .string_
					} $else $if param.typ is int {
						parameter_kinds << .integer
					} $else $if param.typ is bool {
						parameter_kinds << .boolean
					} $else {
						parameter_kinds << .other
					}
				}
			}
			handler := fn [method] [A, X](app_ptr voidptr, context_ptr voidptr, args []string) {
				// Dispatch passes the same A and X used to generate this route table.
				mut app := unsafe { &A(app_ptr) }
				mut user_context := unsafe { &X(context_ptr) }
				$if method.return_type is Result {
					$if method.args.len > 1 || (method.args.len == 1 && method.args[0].typ !is $pointer) {
						app.$method(mut user_context, ...args)
					} $else {
						app.$method(mut user_context)
					}
				} $else $if method.return_type is !Result {
					// A returned error becomes a JSON envelope through error_with.
					$if method.args.len > 1 || (method.args.len == 1 && method.args[0].typ !is $pointer) {
						app.$method(mut user_context, ...args) or {
							user_context.error_with(err)
						}
					} $else {
						app.$method(mut user_context) or { user_context.error_with(err) }
					}
				}
			}
			insert_route_metadata(mut routes, method.name, route_attrs_strings(method.attributes), parameter_names, parameter_kinds, handler)!
		} $else {
			// If we have route attributes, but the wrong return type, return an error
			if has_route_attributes(route_attrs_strings(method.attributes)) {
				return error('method `${method.name}` at `${method.location}` has route attributes but invalid return type. Handler methods must return `veb.Result` or `!veb.Result`')
			}
		}
	}
	$if A is MiddlewareApp {
		for name, initial in routes {
			mut route := initial
			route.middlewares = app_route_handlers(app, route.path)
			route.after_middlewares = app_route_handlers_after(app, route.path)
			routes[name] = route
		}
	}
	return routes
}

// run - start a new veb server, listening to all available addresses, at the specified `port`
pub fn run[A, X](mut global_app A, port int) {
	run_at[A, X](mut global_app, host: '', port: port, family: .ip6) or { panic(err.msg()) }
}

struct SslRequestParams {
	global_app                voidptr
	controllers_sorted        []&ControllerPath
	routes                    &map[string]Route
	benchmark_page_generation bool
	max_request_buffer_size   int
	max_request_body_size     int
	read_header_timeout       time.Duration = http.default_http1_request_head_timeout
}

// render_request dispatches one request without starting a listener and returns
// the completed base context. Read the response from `ctx.res`; fields added to
// the application's context type are only available inside its handlers.
// HTTP and TLS treat leading double slashes as path data. Encoded slashes stay
// within their route parameter until the router has split the path.
// Static file responses retain `return_type` and `return_file`, as on the server.
// X must embed veb.Context. Context, route, and controller configuration errors
// are returned to the caller.
pub fn render_request[A, X](mut app A, req http.Request) !&Context {
	$if X !is veb.Context {
		$for field in X.fields {
			$if field.name == 'Context' && field.is_embed {
				routes := generate_routes[A, X](app)!
				controllers_sorted := check_duplicate_routes_in_controllers[A](app, routes)!
				params := RequestParams{
					controllers_sorted: controllers_sorted
					routes:             &routes
				}
				return handle_request_and_route[A, X](mut app, req, -1, params)
			}
		}
	}
	return error('the application context type must embed veb.Context')
}

fn ssl_enabled(params RunParams) bool {
	return params.ssl_config.cert != '' || params.ssl_config.cert_key != ''
}

fn server_protocol(params RunParams) string {
	if ssl_enabled(params) {
		return 'https'
	}
	return 'http'
}

fn startup_host(params RunParams) string {
	if params.host == '' {
		return 'localhost'
	}
	// Bracket a bare IPv6 literal so the startup URL is valid (e.g. `[::1]`).
	if params.host.contains(':') && !params.host.starts_with('[') {
		return '[${params.host}]'
	}
	return params.host
}

fn listen_addr(params RunParams) string {
	if params.host == '' {
		return ':${params.port}'
	}
	return '${params.host}:${params.port}'
}

// request_read_error_response returns the response for a request that
// `read_request_from_buffered_reader` could not read.
fn request_read_error_response(err IError) http.Response {
	if err is http.HeaderLimitError || err is http.RequestHeaderLimitError {
		return http_431
	}
	if err is RequestBodyLimitError {
		return http_413_close
	}
	return http_400
}

// RequestBodyLimitError is the error for a request whose body has more than
// `RunParams.max_request_body_size` bytes.
struct RequestBodyLimitError {
	Error
}

// Keep framing values from controlling temporary allocation sizes.
const request_body_read_buffer_size = 4096

// msg returns the description of the error.
fn (err RequestBodyLimitError) msg() string {
	return 'the request body is too large'
}

// read_request_from_buffered_reader reads one request. It returns a `RequestBodyLimitError`
// for a body of more than `max_request_body_size` bytes (0 means no limit), and does not
// read the rest of that body.
fn read_request_from_buffered_reader(mut reader io.BufferedReader, max_request_body_size int) !http.Request {
	mut req := http.parse_request_head(mut reader)!
	return read_request_body_from_buffered_reader(mut reader, mut req, max_request_body_size)
}

fn read_request_from_buffered_reader_with_timeout(mut reader io.BufferedReader, max_request_body_size int, mut conn http.RequestReadDeadlineSetter, read_header_timeout time.Duration) !http.Request {
	mut req := http.parse_request_head_with_timeout(mut reader, mut conn, read_header_timeout)!
	return read_request_body_from_buffered_reader(mut reader, mut req, max_request_body_size)
}

fn read_request_body_from_buffered_reader(mut reader io.BufferedReader, mut req http.Request, max_request_body_size int) !http.Request {
	length_values := req.header.values(.content_length)
	if length_values.len > 0 && req.header.contains(.transfer_encoding) {
		return error('conflicting request body framing')
	}
	mut content_length_i := 0
	for i, value in length_values {
		length := parse_request_content_length(value)!
		if i > 0 && length != content_length_i {
			return error('conflicting content lengths')
		}
		content_length_i = length
	}
	if transfer_encoding_is_chunked(req.header) {
		req.data = read_chunked_request_body(mut reader, max_request_body_size)!
		return req
	}
	if content_length_i <= 0 {
		return req
	}
	if max_request_body_size > 0 && content_length_i > max_request_body_size {
		return RequestBodyLimitError{}
	}
	mut body := strings.new_builder(0)
	mut read_buffer := []u8{}
	read_request_body_bytes(mut reader, content_length_i, mut body, mut read_buffer)!
	req.data = body.str()
	return req
}

// parse_request_content_length rejects prefixes, signs, junk, and integer overflow.
fn parse_request_content_length(value string) !int {
	if value.len == 0 {
		return error('invalid content length')
	}
	mut length := 0
	for byte in value {
		if byte < `0` || byte > `9` {
			return error('invalid content length')
		}
		digit := int(byte - `0`)
		if length > (max_int - digit) / 10 {
			return error('content length too large')
		}
		length = length * 10 + digit
	}
	return length
}

fn transfer_encoding_is_chunked(header http.Header) bool {
	transfer_encoding := header.get(.transfer_encoding) or { return false }
	for word in transfer_encoding.to_lower().split(',') {
		if word.trim_space() == 'chunked' {
			return true
		}
	}
	return false
}

fn read_chunked_request_body(mut reader io.BufferedReader, max_request_body_size int) !string {
	mut sb := strings.new_builder(1024)
	mut read_buffer := []u8{}
	for {
		mut chunk_size_line := reader.read_line()!
		if semicolon_idx := chunk_size_line.index(';') {
			chunk_size_line = chunk_size_line[..semicolon_idx]
		}
		chunk_size_line = chunk_size_line.trim_space()
		if chunk_size_line.len == 0 {
			return error('invalid chunk size line')
		}
		for byte in chunk_size_line {
			if !((byte >= `0` && byte <= `9`) || (byte >= `a` && byte <= `f`)
				|| (byte >= `A` && byte <= `F`)) {
				return error('invalid chunk size line')
			}
		}
		chunk_size_u64 := strconv.parse_uint(chunk_size_line, 16, 64) or {
			return error('invalid chunk size line')
		}
		if chunk_size_u64 > u64(max_int) {
			return error('chunk size too large')
		}
		chunk_size := int(chunk_size_u64)
		if chunk_size == 0 {
			for {
				trailer := reader.read_line()!
				if trailer == '' {
					return sb.str()
				}
			}
		}
		if max_request_body_size > 0 {
			if sb.len > max_request_body_size {
				return RequestBodyLimitError{}
			}
			if chunk_size > max_request_body_size - sb.len {
				return RequestBodyLimitError{}
			}
		}
		if chunk_size > max_int - sb.len {
			return error('chunked request body is too large')
		}
		read_request_body_bytes(mut reader, chunk_size, mut sb, mut read_buffer)!
		mut delimiter := []u8{len: 2}
		read_exact_bytes(mut reader, mut delimiter)!
		if delimiter[0] != `\r` || delimiter[1] != `\n` {
			return error('invalid chunk delimiter')
		}
	}
	return error('invalid chunked body')
}

fn read_request_body_bytes(mut reader io.Reader, body_length int, mut body strings.Builder, mut buffer []u8) ! {
	if body_length <= 0 {
		return
	}
	buffer_length := if body_length < request_body_read_buffer_size {
		body_length
	} else {
		request_body_read_buffer_size
	}
	if buffer.len < buffer_length {
		buffer = []u8{len: buffer_length}
	}
	mut remaining := body_length
	for remaining > 0 {
		read_length := if remaining < buffer.len { remaining } else { buffer.len }
		read_exact_bytes(mut reader, mut buffer[..read_length])!
		body.write(buffer[..read_length])!
		remaining -= read_length
	}
}

fn read_exact_bytes(mut reader io.Reader, mut buf []u8) ! {
	mut offset := 0
	for offset < buf.len {
		n := reader.read(mut buf[offset..]) or {
			if err is io.Eof {
				return error('unexpected end of request body')
			}
			return err
		}
		if n <= 0 {
			return error('unexpected end of request body')
		}
		offset += n
	}
}

fn handle_ssl_request[A, X](req http.Request, params &SslRequestParams, takeover ?&TlsTakeover) ?&Context {
	mut global_app := unsafe { &A(params.global_app) }
	$if A is RequestActivityApp {
		global_app.before_handle_request(req)
	}
	defer {
		$if A is RequestActivityApp {
			global_app.after_handle_request(req)
		}
	}

	page_gen_start := time.ticks()
	mut url := urllib.parse_request_uri(req.url) or {
		eprintln('[veb] error parsing path "${req.url}": ${err}')
		return none
	}
	query := parse_query_from_url(url)
	form, files, pending_json := parse_initial_form(req) or {
		eprintln('[veb] error parsing form: ${err.msg()}')
		return none
	}
	host_with_port := req.header.get(.host) or { '' }
	host := request_host_name(host_with_port)
	mut ctx := &Context{
		req:               req
		page_gen_start:    page_gen_start
		query:             query
		form:              form
		files:             files
		pending_json_form: pending_json
		tls_takeover:      takeover
	}
	ctx.client_wants_to_close = request_has_connection_close(req)
	mut user_context := X{
		Context: ctx
	}
	$if A is StaticApp {
		ctx.custom_mime_types_ref = unsafe { &global_app.static_mime_types }
	}
	// Match controller paths first, unless the main app serves this path
	// statically: app static files take precedence over controllers, and are
	// served from dispatch_route below, after the global middleware runs.
	$if A is ControllerInterface {
		if !app_serves_static_file(global_app, req.header.get(.accept) or { '' }, url.path,
			host) {
			if completed_context := handle_controllers[X](params.controllers_sorted, ctx, mut url,
				host) {
				return completed_context
			}
		}
	}
	handle_route[A, X](mut global_app, mut user_context, url, host, params.routes)
	// Preserve the handled context on the heap before the stack-local user context goes away.
	ctx.preserve_for_response_writer(mut user_context.Context)
	return ctx
}

fn connection_option(header http.Header) string {
	mut option := ''
	for value in header.values(.connection) {
		for part in value.split(',') {
			token := part.trim_space()
			if ascii_eq_ignore_case(token, 'close') {
				return 'close'
			}
			if ascii_eq_ignore_case(token, 'keep-alive') {
				option = 'keep-alive'
			}
		}
	}
	return option
}

fn request_has_connection_close(req http.Request) bool {
	return connection_option(req.header) == 'close'
}

fn request_host_name(host_with_port string) string {
	if host_with_port.len == 0 {
		return ''
	}
	if host_with_port[0] == `[` {
		end := host_with_port.index_u8(`]`)
		if end > 0 {
			return host_with_port[1..end]
		}
		return host_with_port
	}
	colon := host_with_port.last_index_u8(`:`)
	if colon == -1 {
		return host_with_port
	}
	for i in 0 .. colon {
		if host_with_port[i] == `:` {
			return host_with_port
		}
	}
	return host_with_port[..colon]
}

fn ascii_eq_ignore_case(a string, b string) bool {
	if a.len != b.len {
		return false
	}
	for i in 0 .. a.len {
		mut ca := a[i]
		if ca >= `A` && ca <= `Z` {
			ca += 32
		}
		mut cb := b[i]
		if cb >= `A` && cb <= `Z` {
			cb += 32
		}
		if ca != cb {
			return false
		}
	}
	return true
}

fn should_close_connection(req &http.Request, resp &http.Response, client_wants_to_close bool) bool {
	if client_wants_to_close {
		return true
	}
	resp_conn := connection_option(resp.header)
	if resp_conn != '' {
		return resp_conn == 'close'
	}
	req_conn := connection_option(req.header)
	if req_conn != '' {
		return req_conn == 'close'
	}
	return req.version != .v1_1
}

interface BeforeAcceptApp {
mut:
	before_accept_loop()
}

interface HasBeforeRequestOnContext {
mut:
	before_request()
}

interface HasTeardownOnContext {
mut:
	teardown_request()
}

// Providers read live app configuration, including middleware added by a handler.
// Only these small adapters depend on the controller type.
struct RouteDispatch {
	app voidptr
mut:
	global_handlers       fn (voidptr) []voidptr                         = unsafe { nil }
	global_handlers_after fn (voidptr) []voidptr                         = unsafe { nil }
	serve_static          fn (voidptr, voidptr, urllib.URL, string) bool = unsafe { nil }
}

fn handle_route[A, X](mut app A, mut user_context X, url urllib.URL, host string, routes &map[string]Route) {
	mut dispatch := RouteDispatch{ app: voidptr(&app) }
	$if A is MiddlewareApp {
		dispatch.global_handlers = fn [A](app_ptr voidptr) []voidptr {
			// The provider is installed only for the concrete app passed to dispatch.
			return app_global_handlers(unsafe { &A(app_ptr) })
		}
		dispatch.global_handlers_after = fn [A](app_ptr voidptr) []voidptr {
			return app_global_handlers_after(unsafe { &A(app_ptr) })
		}
	}
	$if A is StaticApp {
		dispatch.serve_static = fn [A, X](app_ptr voidptr, context_ptr voidptr, url urllib.URL, host string) bool {
			// Both pointers retain the types used by this controller's route table.
			app := unsafe { &A(app_ptr) }
			mut user_context := unsafe { &X(context_ptr) }
			sh := static_handler_config(app.static_files, static_fs_routes(app),
				app.static_mime_types, app.static_hosts, app.static_prefixes,
				app.enable_static_gzip, app.enable_static_zstd,
				app.enable_static_compression, app.static_compression_max_size,
				app.static_compression_mime_types, app.enable_markdown_negotiation)
			return serve_static_route[X](sh, mut user_context, url, host)
		}
	}

	// An app declares the peers veb may believe forwarding headers from with a
	// `trusted_proxies` field; copy it into the request context where `ip()`
	// reads it. This is comptime-unrolled like the middleware lookup below, so
	// an app without the field compiles to nothing here.
	$if A is $struct {
		$for field in A.fields {
			$if field.name == 'trusted_proxies' {
				user_context.Context.trusted_proxies = app.$(field.name)
			}
		}
	}

	dispatch_route[X](mut user_context, url, host, routes, dispatch)
}

// Keep static serving reachable only when an app actually implements StaticApp.
fn serve_static_route[X](sh StaticHandler, mut user_context X, url urllib.URL, host string) bool {
	is_root_path := url.path.len == 0 || url.path == '/'
	if is_root_path && !sh.enable_markdown_negotiation && !sh.has_static_file('/')
		&& !sh.has_static_file('/index.html') && !sh.has_static_file('/index.htm') {
		return false
	}
	return serve_if_static[X](sh, mut user_context, url, host)
}

// dispatch_route shares request processing across controllers with the same context.
// Route selection and argument preparation use metadata; only the selected
// route's callback invokes a concrete controller method.
fn dispatch_route[X](mut user_context X, url urllib.URL, host string, routes &map[string]Route, dispatch RouteDispatch) {
	mut route := Route{}
	mut middleware_has_sent_response := false
	mut not_found := false
	// Set once the request enters the routed pipeline: veb's own livereload
	// endpoints answer before that and must not run the application's teardown.
	mut routed := false

	// Defers run in reverse order, so the teardown below runs last: after the
	// response is prepared and even when finalizing it panics. It is called by
	// name, not from a lease or callback list: it is static and typed by context.
	defer {
		if routed {
			teardown_route[X](mut user_context, url.path)
		}
	}
	defer {
		// A panicking handler must not take the server down with it. Nothing between
		// here and the accept loop recovers, so without this the process exits.
		// `recover()` only stops the panic when called directly in a defer block, and
		// V does not allow `return` in one, so recovery prepares its response here and
		// skips the after-middleware through the else branch.
		if msg := recover() {
			handle_route_panic[X](mut user_context, url.path, msg)
		} else {
			finish_route[X](dispatch, mut user_context, route, url.path, not_found,
				middleware_has_sent_response)
		}
		// Free the handler slots a throttle took for this request on every way
		// out, including the 404 and refusing-middleware paths that skip the
		// after-middleware above.
		if user_context.Context.throttle_leases.len > 0 {
			user_context.Context.release_throttle_leases()
		}
	}

	$if veb_livereload ? {
		if url.path.starts_with('/veb_livereload/') {
			if url.path.ends_with('/events') {
				user_context.handle_veb_livereload_events()
				return
			}
			$if veb_livereload_polling ? {
				if url.path.ends_with('current') {
					user_context.handle_veb_livereload_current()
					return
				}
			}
			if url.path.ends_with('script.js') {
				user_context.handle_veb_livereload_script()
				return
			}
		}
	}

	// first execute before_request
	routed = true
	$if X is HasBeforeRequestOnContext {
		user_context.before_request()
	}
	// user_context.before_request()
	if user_context.Context.done {
		return
	}
	$if trace_prealloc ? {
		unsafe { prealloc_scope_checkpoint(c'veb before_request done') }
	}

	// then execute global middleware functions
	if dispatch.global_handlers != nil {
		if validate_middleware[X](mut user_context, dispatch.global_handlers(dispatch.app)) == false {
			middleware_has_sent_response = true
			return
		}
	}

	if dispatch.serve_static != nil
		&& dispatch.serve_static(dispatch.app, voidptr(&user_context), url, host) {
		return
	}
	$if trace_prealloc ? {
		unsafe { prealloc_scope_checkpoint(c'veb route static checked') }
	}
	$if trace_prealloc ? {
		unsafe { prealloc_scope_checkpoint(c'veb before route match') }
	}

	if matched := select_route(routes, url, host, user_context.Context.req.method) {
		route = matched.route
		user_context.Context.matched_route_path = route.path
		if dispatch.global_handlers != nil {
			if !validate_middleware[X](mut user_context, get_handlers_for_method(route.middlewares,
				user_context.Context.req.method)) {
				middleware_has_sent_response = true
				return
			}
		}
		if user_context.Context.pending_json_form {
			user_context.request_error('Failed to parse form data: JSON body is still encoded')
			return
		}
		mut args := matched.params
		if matched.from_data {
			// The query is parsed for every method, the body only for methods
			// that can carry a form. Bind each method from what was parsed for
			// it, so PUT/PATCH/DELETE handlers run like GET/POST ones.
			data := if user_context.Context.req.method in methods_with_form {
				user_context.Context.form
			} else {
				user_context.Context.query
			}
			for i, name in route.parameter_names {
				value := data[name]
				if i < route.parameter_kinds.len {
					msg := route_param_error(name, route.parameter_kinds[i], value)
					if msg != '' {
						user_context.request_error(msg)
						return
					}
				}
				args << value
			}
		} else {
			// Path parameters arrive positionally, in the order the route declares
			// them, which is the order the dispatcher passes them on.
			for i, value in args {
				if i < route.parameter_kinds.len && i < route.parameter_names.len {
					msg := route_param_error(route.parameter_names[i], route.parameter_kinds[i],
						value)
					if msg != '' {
						user_context.request_error(msg)
						return
					}
				}
			}
		}
		if route.parameter_names.len > 0 {
			if !matched.from_data && args.len != route.parameter_names.len {
				eprintln('[veb] warning: uneven parameters count (${route.parameter_names.len + 1}) in `${matched.name}`, compared to the veb route `${route.path}` (${args.len})')
			}
		}
		$if trace_prealloc ? {
			unsafe { prealloc_scope_checkpoint(c'veb before route handler') }
		}
		route.handler(dispatch.app, voidptr(&user_context), args)
		$if trace_prealloc ? {
			unsafe { prealloc_scope_checkpoint(c'veb after route handler') }
		}
		return
	}
	// no route matched this method. A route that matches the path but not the
	// verb is a 405 with an `Allow` header, which is what a client needs to
	// discover the right method; a path nothing claims stays a 404.
	// `not_found` is deliberately left false, so after-middleware such as
	// compression still runs over the response this function sends.
	if mismatch := select_route_ignoring_method(routes, url, host) {
		user_context.Context.matched_route_path = mismatch.route.path
		user_context.method_not_allowed(allowed_methods_for_route(routes, mismatch, url.path, host))
		return
	}
	// return 404
	user_context.not_found()
	not_found = true
	return
}

// handle_route_panic builds the fallback response after a handler or middleware panics.
// It is specialized by context type, so this reset is emitted once per context
// type instead of once per controller type.
fn handle_route_panic[X](mut user_context X, path string, msg string) {
	eprintln('[veb] handler for route "${path}" panicked: ${msg}')
	// A takeover handler owns the connection and may already have written to it.
	if user_context.Context.takeover_mode == .none {
		// Discard the prepared representation, including file streaming and framing.
		// server_error replaces and frees the old body through send_response_to_client.
		user_context.Context.done = false
		user_context.Context.return_type = .normal
		user_context.Context.return_file = ''
		user_context.Context.content_type = ''
		user_context.Context.already_compressed = false
		for header in [http.CommonHeader.content_type, .content_length, .content_encoding,
			.transfer_encoding, .trailer, .content_range, .content_disposition, .accept_ranges,
			.etag, .last_modified, .cache_control, .expires, .age, .location] {
			user_context.Context.res.header.delete(header)
		}
		user_context.server_error('Internal Server Error')
	}
}

// finish_route runs after-handlers once per request, shared by context type.
fn finish_route[X](dispatch RouteDispatch, mut user_context X, route Route, path string, not_found bool, middleware_has_sent_response bool) {
	// This runs inside dispatch_route's recovery defer, so that defer cannot
	// recover a new panic from an after-middleware. Recover here instead, then
	// let dispatch_route finish releasing this request's throttle leases.
	defer {
		if msg := recover() {
			handle_route_panic[X](mut user_context, path, msg)
		}
	}
	// execute middleware functions after veb is done and before the response is send
	mut was_done := true
	if dispatch.global_handlers_after != nil {
		// A deferred (`after`) response does not exist yet: the timer
		// thread writes it later, so framing middleware (compression,
		// ...) must not touch this context now. Throttle leases in the
		// caller are still freed.
		if !not_found && !middleware_has_sent_response && !user_context.Context.deferred {
			// if the middleware doesn't send an alternate response, but only changes the
			// response object we only have to check if the `done` was previously set to true
			was_done = user_context.Context.done
			// Mark the handler's representation header values before middleware
			// runs: they stay readable and editable, and a header the middleware
			// writes afterwards is explicit even when it repeats the old value.
			user_context.Context.mark_response_headers()
			// reset `done` so the middleware functions can return a different response
			// 1 time only, since the `done` guard is still present in
			// `Context.send_response_to_client`
			user_context.Context.done = false

			// no need to check the result of `validate_middleware`, since a response has to be sent
			// anyhow. This function makes sure no further middleware is executed.
			validate_middleware[X](mut user_context, dispatch.global_handlers_after(dispatch.app))
			// skip route-specific after-middleware if global already sent a response
			if !user_context.Context.done {
				validate_middleware[X](mut user_context, get_handlers_for_method(route.after_middlewares,
					user_context.Context.req.method))
			}
			// Preserve an after-middleware response, or restore the handler response state.
			user_context.Context.done = user_context.Context.done || was_done
			user_context.Context.clear_response_header_marks()
		}
	}
	// send only the headers, because if the response body is too big, TcpConn code will
	// actually block, because it has to wait for the socket to become ready to write. veb
	// will handle this case.
	if !was_done && !user_context.Context.done && user_context.Context.takeover_mode == .none {
		eprintln('[veb] handler for route "${path}" does not send any data!')
		// send response anyway so the connection won't block
		// fast_send_resp_header(mut user_context.conn, user_context.res) or {}
	} else if user_context.Context.takeover_mode == .none {
		// fast_send_resp_header(mut user_context.conn, user_context.res) or {}
	}
	// Context.takeover_mode is set, so the user must send a response.
}

// RouteMatch holds runtime routing work shared by all controller types.
struct RouteMatch {
	name      string
	route     Route
	params    []string
	from_data bool
}

// teardown_route runs `teardown_request` as the last step of `dispatch_route`;
// its panic is logged, since nothing up to the accept loop recovers.
fn teardown_route[X](mut user_context X, path string) {
	defer {
		if msg := recover() {
			eprintln('[veb] teardown for route "${path}" panicked: ${msg}')
		}
	}
	$if X is HasTeardownOnContext {
		user_context.teardown_request()
	}
}

// route_param_error checks one request value against the kind of handler
// parameter it will fill, and returns '' when the value is acceptable. A
// missing or unparsable value for a non-string parameter used to be coerced to
// a zero while the handler answered 200; now it is the message for a 400.
fn route_param_error(name string, kind ParamKind, value string) string {
	match kind {
		.string_, .other {
			return ''
		}
		.integer {
			if value == '' {
				return 'missing integer value for parameter "${name}"'
			}
			_ = strconv.atoi(value) or {
				return 'invalid integer value "${value}" for parameter "${name}"'
			}
			return ''
		}
		.boolean {
			if value != 'true' && value != 'false' {
				return 'invalid boolean value "${value}" for parameter "${name}": expected true or false'
			}
			return ''
		}
	}
}

// select_route finds the route for method, the URL and the host. A HEAD
// request falls back to the GET route of the same resource when no route
// declares HEAD itself: RFC 9110 section 9.1 requires GET and HEAD to go
// together, and the response writer already strips the payload of HEAD
// responses while keeping their advertised length.
fn select_route(routes &map[string]Route, url &urllib.URL, host string, method http.Method) ?RouteMatch {
	if matched := select_route_declaring_method(routes, url, host, method) {
		return matched
	}
	if method == .head {
		return select_route_declaring_method(routes, url, host, .get)
	}
	return none
}

// select_route_declaring_method matches only routes that list method itself.
fn select_route_declaring_method(routes &map[string]Route, url &urllib.URL, host string, method http.Method) ?RouteMatch {
	is_root := url.path.len == 0 || url.path == '/'
	if is_root {
		if index_route := (*routes)['index'] {
			if method in index_route.methods && (index_route.host == '' || index_route.host == host)
				&& index_route.path in ['/', '/index'] {
				return RouteMatch{ name: 'index', route: index_route, from_data: true }
			}
		}
	}
	url_words := request_route_words(url)
	mut variadic_match := RouteMatch{}
	for name, route in *routes {
		if method !in route.methods || (route.host != '' && route.host != host) {
			continue
		}
		if (!route.path.contains('/:') && url_words == route.words)
			|| (url_words.len == 0 && route.words.len == 1 && route.words[0] == 'index' && name == 'index') {
			return RouteMatch{ name: name, route: route, from_data: true }
		}
		if params := route_matches(url_words, route.words) {
			if !route_is_variadic(route.words) {
				return RouteMatch{ name: name, route: route, params: params }
			}
			if should_prefer_variadic_route(route.words, variadic_match.route.words) {
				variadic_match = RouteMatch{ name: name, route: route, params: params }
			}
		}
	}
	if variadic_match.name != '' {
		return variadic_match
	}
	return none
}

fn route_is_variadic(route_words []string) bool {
	return route_words.len > 0 && route_words[route_words.len - 1].ends_with('...')
}

// route_path_matches reports whether a route's path matches the request path,
// ignoring the HTTP method. Method-insensitive matching is what separates a
// 405 ("right path, wrong verb") from a 404 ("no such path").
fn route_path_matches(url_words []string, route_words []string) bool {
	if route_words.len == 0 && url_words.len == 0 {
		return true
	}
	if _ := route_matches(url_words, route_words) {
		return true
	}
	return false
}

// select_route_ignoring_method finds a route by path and host alone. It runs
// only on the path where select_route already failed, so it costs nothing on a
// request that a handler answers, and it prefers an exact route over a variadic
// one so the `Allow` header names the route the caller most likely meant.
fn select_route_ignoring_method(routes &map[string]Route, url &urllib.URL, host string) ?RouteMatch {
	is_root := url.path.len == 0 || url.path == '/'
	if is_root {
		if index_route := (*routes)['index'] {
			if (index_route.host == '' || index_route.host == host)
				&& index_route.path in ['/', '/index'] {
				return RouteMatch{ name: 'index', route: index_route, from_data: true }
			}
		}
	}
	url_words := request_route_words(url)
	mut variadic_match := RouteMatch{}
	for name, route in *routes {
		if route.host != '' && route.host != host {
			continue
		}
		if !route_path_matches(url_words, route.words) {
			continue
		}
		if !route_is_variadic(route.words) {
			return RouteMatch{ name: name, route: route, from_data: !route.path.contains('/:') }
		}
		if should_prefer_variadic_route(route.words, variadic_match.route.words) {
			variadic_match = RouteMatch{ name: name, route: route }
		}
	}
	if variadic_match.name != '' {
		return variadic_match
	}
	return none
}

// allowed_methods_for_route combines handlers for the selected resource without
// including other route patterns that happen to match this particular URL.
// A GET route also answers HEAD (see select_route), so HEAD is listed for it.
fn allowed_methods_for_route(routes &map[string]Route, selected RouteMatch, path string, host string) []http.Method {
	is_root := path.len == 0 || path == '/'
	selected_words := if is_root && selected.name == 'index' {
		[]string{}
	} else {
		selected.route.words
	}
	mut allowed := []http.Method{}
	for name, route in *routes {
		if route.host != '' && route.host != host {
			continue
		}
		// Only the index handler has the implicit / alias for /index.
		words := if is_root && name == 'index' && route.path in ['/', '/index'] {
			[]string{}
		} else {
			route.words
		}
		if !same_route_pattern(selected_words, words) {
			continue
		}
		for method in route.methods {
			if method !in allowed {
				allowed << method
			}
		}
	}
	// Keep HEAD next to the GET it is served by. An explicit HEAD handler is
	// already in the list, so it is not repeated.
	if http.Method.get in allowed && http.Method.head !in allowed {
		mut head_pos := 0
		for i, method in allowed {
			if method == .get {
				head_pos = i + 1
				break
			}
		}
		allowed.insert(head_pos, http.Method.head)
	}
	return allowed
}

fn same_route_pattern(left []string, right []string) bool {
	if left.len != right.len {
		return false
	}
	for i, word in left {
		if word == right[i] {
			continue
		}
		// Parameter names do not change the resource, but a variadic tail does.
		if word.starts_with(':') && right[i].starts_with(':')
			&& word.ends_with('...') == right[i].ends_with('...') {
			continue
		}
		return false
	}
	return true
}

fn should_prefer_variadic_route(candidate []string, current []string) bool {
	if current.len == 0 {
		return true
	}
	if candidate.len != current.len {
		return candidate.len > current.len
	}
	return variadic_route_static_parts(candidate) > variadic_route_static_parts(current)
}

fn variadic_route_static_parts(route_words []string) int {
	mut static_parts := 0
	for route_word in route_words[..route_words.len - 1] {
		if !route_word.starts_with(':') {
			static_parts++
		}
	}
	return static_parts
}

fn route_matches(url_words []string, route_words []string) ?[]string {
	// URL path should be at least as long as the route path
	// except for the catchall route (`/:path...`)
	if route_words.len == 1 && route_words[0].starts_with(':') && route_words[0].ends_with('...') {
		return ['/' + url_words.join('/')]
	}
	if url_words.len < route_words.len {
		return none
	}
	mut params := []string{cap: url_words.len}
	if url_words.len == route_words.len {
		for i in 0 .. url_words.len {
			if route_words[i].starts_with(':') {
				// We found a path parameter
				params << url_words[i]
			} else if route_words[i] != url_words[i] {
				// This url does not match the route
				return none
			}
		}
		return params
	}

	// The last route can end with ... indicating an array
	if route_words.len == 0 || !route_words[route_words.len - 1].ends_with('...') {
		return none
	}

	for i in 0 .. route_words.len - 1 {
		if route_words[i].starts_with(':') {
			// We found a path parameter
			params << url_words[i]
		} else if route_words[i] != url_words[i] {
			// This url does not match the route
			return none
		}
	}
	params << url_words[route_words.len - 1..url_words.len].join('/')
	return params
}

// StaticFileResolution is the static file and mime type a request path maps
// to. resolve_static_file computes it without serving anything, so callers
// can peek whether a request targets a static file. `fs_file` is set instead
// of `file_path` when the file comes from an `io.fs` filesystem.
struct StaticFileResolution {
mut:
	file_path string
	mime_type string
	fs_file   ?StaticFSFile
}

// resolve_static_file maps a request path to the static file and mime type
// configured for it, or none when no static file matches.
fn resolve_static_file(static_handler StaticHandler, accept_header string, path string, host string) ?StaticFileResolution {
	// TODO: handle url parameters properly - for now, ignore them
	mut asked_path := path
	if !static_handler.enable_markdown_negotiation && asked_path == '/'
		&& !static_handler.has_static_file('/') && !static_handler.has_static_file('/index.html')
		&& !static_handler.has_static_file('/index.htm') {
		return none
	}
	if !static_handler.enable_markdown_negotiation
		&& !static_handler.may_contain_static_path(asked_path) {
		return none
	}

	// Content negotiation for markdown files (if enabled)
	if static_handler.enable_markdown_negotiation {
		if accept_header.contains('text/markdown') {
			// Try markdown variants in order of priority
			markdown_variants := [
				asked_path + '.md',
				asked_path + '.html.md',
				asked_path + '/index.html.md',
			]

			for variant in markdown_variants {
				if static_handler.has_static_file(variant) {
					asked_path = variant
					break
				}
			}
		}
	}

	// A directory name can contain dots, as in /docs/v1.2.
	if !asked_path.ends_with('/') && !static_handler.has_static_file(asked_path) {
		asked_path += '/'
	}

	if asked_path.ends_with('/') {
		// Check for markdown index first if Accept header requests it and feature is enabled
		if static_handler.enable_markdown_negotiation {
			if accept_header.contains('text/markdown')
				&& static_handler.has_static_file(asked_path + 'index.html.md') {
				asked_path += 'index.html.md'
			} else if static_handler.has_static_file(asked_path + 'index.html') {
				asked_path += 'index.html'
			} else if static_handler.has_static_file(asked_path + 'index.htm') {
				asked_path += 'index.htm'
			}
		} else if static_handler.has_static_file(asked_path + 'index.html') {
			asked_path += 'index.html'
		} else if static_handler.has_static_file(asked_path + 'index.htm') {
			asked_path += 'index.htm'
		}
	}
	mut resolution := StaticFileResolution{}
	mut source_path := ''
	if static_file := static_handler.static_files[asked_path] {
		if static_file == '' {
			return none
		}
		resolution.file_path = static_file
		source_path = static_file
	} else if fs_file := static_handler.static_fs_files[asked_path] {
		resolution.fs_file = fs_file
		source_path = fs_file.path
	} else {
		return none
	}

	// StaticHandler ensures that the mime type exists on either the App or in veb
	ext := os.file_ext(source_path).to_lower()
	mut mime_type := static_handler.static_mime_types[ext] or { mime_types[ext] }

	static_host := static_handler.static_hosts[asked_path] or { '' }
	if mime_type == '' {
		return none
	}
	if static_host != '' && static_host != host {
		return none
	}
	resolution.mime_type = mime_type
	return resolution
}

// app_serves_static_file reports whether the main app maps a static file for
// the request path. App static files take precedence over controllers, but
// they are served from dispatch_route (see handle_route), after the global
// middleware runs — a controller claims every path under its prefix, so
// consulting it first would hide them.
fn app_serves_static_file[A](app &A, accept_header string, path string, host string) bool {
	$if A is StaticApp {
		sh := static_handler_config(app.static_files, static_fs_routes(app),
			app.static_mime_types, app.static_hosts, app.static_prefixes,
			app.enable_static_gzip, app.enable_static_zstd, app.enable_static_compression,
			app.static_compression_max_size, app.static_compression_mime_types,
			app.enable_markdown_negotiation)
		if resolve_static_file(sh, accept_header, path, host) != none {
			return true
		}
	}
	return false
}

// check if request is for a static file and serves it
// returns true if we served a static file, false otherwise
fn serve_if_static[X](app StaticHandler, mut user_context X, url urllib.URL, host string) bool {
	resolved := resolve_static_file(app, user_context.req.header.get(.accept) or { '' },
		url.path, host) or { return false }

	// Static files are only served for retrieval methods. RFC 9110 section
	// 13.2.1 gives the method check precedence over conditional evaluation,
	// so conditional headers never admit a non-retrieval method.
	if user_context.req.method != .get && user_context.req.method != .head {
		user_context.method_not_allowed([http.Method.get, http.Method.head])
		return true
	}

	// Configure static file compression settings
	user_context.set_static_compression_config(app.enable_static_gzip,
		app.enable_static_zstd, app.enable_static_compression, if app.static_compression_max_size >= 0 {
			app.static_compression_max_size
		} else {
			1048576 // Default: 1MB
		}, app.static_compression_mime_types)

	if fs_file := resolved.fs_file {
		user_context.send_fs_file(resolved.mime_type, fs_file.filesystem, fs_file.path)
		return true
	}
	user_context.send_file(resolved.mime_type, resolved.file_path)
	return true
}

fn (sh StaticHandler) may_contain_static_path(path string) bool {
	if sh.static_prefixes.len == 0 || path == '/' {
		return true
	}
	for prefix in sh.static_prefixes {
		if prefix.ends_with('/') {
			// Also accept the prefix without its trailing slash: the
			// slash-appending logic in serve_if_static resolves it to
			// the directory index (e.g. `/sub` serves `/sub/index.html`).
			if path.starts_with(prefix) || path == prefix.trim_right('/') {
				return true
			}
		} else if path == prefix {
			return true
		}
	}
	return false
}

fn static_handler_config(static_files map[string]string, static_fs_files map[string]StaticFSFile, static_mime_types map[string]string, static_hosts map[string]string, static_prefixes []string, enable_static_gzip bool, enable_static_zstd bool, enable_static_compression bool, static_compression_max_size int, static_compression_mime_types []string, enable_markdown_negotiation bool) StaticHandler {
	return StaticHandler{
		static_files:                  static_files
		static_fs_files:               static_fs_files
		static_mime_types:             static_mime_types
		static_hosts:                  static_hosts
		static_prefixes:               static_prefixes
		enable_static_gzip:            enable_static_gzip
		enable_static_zstd:            enable_static_zstd
		enable_static_compression:     enable_static_compression
		static_compression_max_size:   static_compression_max_size
		static_compression_mime_types: static_compression_mime_types
		enable_markdown_negotiation:   enable_markdown_negotiation
	}
}

// send a string over `conn`
fn send_string(mut conn net.TcpConn, s string) ! {
	$if trace_send_string_conn ? {
		eprintln('> send_string: conn: ${ptr_str(conn)}')
	}
	$if trace_response ? {
		eprintln('> send_string:\n${s}\n')
	}
	if voidptr(conn) == nil {
		return error('connection was closed before send_string')
	}
	conn.write_string(s)!
}

// Set s to the form error
pub fn (mut ctx Context) error(s string) {
	eprintln('[veb] Context.error: ${s}')
	ctx.form_error = s
}

fn fast_send_resp_header(mut conn net.TcpConn, resp http.Response) ! {
	mut sb := strings.new_builder(resp.body.len + 200)
	defer { unsafe { sb.free() } }
	sb.write_string('HTTP/')
	sb.write_string(resp.http_version)
	sb.write_string(' ')
	sb.write_decimal(resp.status_code)
	sb.write_string(' ')
	sb.write_string(resp.status_msg)
	sb.write_string('\r\n')

	resp.header.render_into_sb(mut sb,
		version: resp.version()
	)
	sb.write_string('\r\n')
	// send_string finishes writing and tracing before the builder is freed.
	send_string(mut conn, unsafe { tos(sb.data, sb.len) })!
}

// Formats resp to a string suitable for HTTP response transmission
// A fast version of `resp.bytestr()` used with
// `send_string(mut ctx.conn, resp.bytestr())`
fn fast_send_resp(mut conn net.TcpConn, resp http.Response) ! {
	fast_send_resp_header(mut conn, resp)!
	send_string(mut conn, resp.body)!
}
