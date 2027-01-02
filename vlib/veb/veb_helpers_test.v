// vtest build: !use_openssl? // the TLS configuration below is the mbedtls one
// Coverage for the request, routing, and static helpers in `veb.v`.
//
// Every test drives the real helper rather than reimplementing it: URL parsing,
// framing and limit errors, connection persistence, route matching, and static
// resolution. The livereload events endpoint is covered in its
// `-d veb_livereload` test file.
module veb

import io
import net.http
import net.mbedtls
import net.urllib
import strings

struct VebHelpersApp {}

struct VebHelpersContext {
	Context
}

struct VebHelpersEmptyReader {}

fn (mut r VebHelpersEmptyReader) read(mut buf []u8) !int {
	_ = buf
	return io.Eof{}
}

fn veb_helpers_new_ctx() VebHelpersContext {
	return VebHelpersContext{
		Context: Context{
			req:   http.Request{
				method: .get
				url:    '/items/42'
				header: http.new_header_from_map({
					http.CommonHeader.host: 'localhost'
				})
			}
			query: {}
			form:  {}
			files: {}
			res:   http.Response{
				header: http.new_header()
			}
		}
	}
}

fn veb_helpers_ssl_params(cert string) RunParams {
	return RunParams{
		ssl_config: mbedtls.SSLConnectConfig{
			cert: cert
		}
	}
}

fn veb_helpers_uneven_handler(_ voidptr, context voidptr, args []string) {
	mut ctx := unsafe { &VebHelpersContext(context) }
	ctx.res.status_code = int(http.Status.ok)
	ctx.res.body = 'args:' + args.join(',')
	ctx.done = true
}

fn test_server_protocol_follows_ssl_config() {
	assert ssl_enabled(RunParams{}) == false
	assert server_protocol(RunParams{}) == 'http'
	params := veb_helpers_ssl_params('cert.pem')
	assert ssl_enabled(params) == true
	assert server_protocol(params) == 'https'
}

fn test_startup_host_and_listen_addr_cover_defaults_and_ipv6() {
	assert startup_host(RunParams{}) == 'localhost'
	assert startup_host(RunParams{ host: 'example.com' }) == 'example.com'
	assert startup_host(RunParams{ host: '::1' }) == '[::1]'
	assert startup_host(RunParams{ host: '[::1]' }) == '[::1]'
	assert listen_addr(RunParams{ port: 8080 }) == ':8080'
	assert listen_addr(RunParams{ host: '127.0.0.1', port: 8080 }) == '127.0.0.1:8080'
}

fn test_request_body_limit_error_message() {
	err := RequestBodyLimitError{}
	assert err.msg() == 'the request body is too large'
}

fn test_validate_transfer_encoding_rejects_unsupported_codings() {
	assert validate_transfer_encoding(http.new_header())! == false
	assert validate_transfer_encoding(http.new_header(
		key:   .transfer_encoding
		value: 'CHUNKED'
	))! == true
	for value in ['gzip', 'identity', 'gzip, chunked', 'chunked, gzip'] {
		header := http.new_header(key: .transfer_encoding, value: value)
		validate_transfer_encoding(header) or { continue }
		assert false, 'accepted unsupported transfer encoding "${value}"'
	}
	mut repeated := http.new_header()
	repeated.add(.transfer_encoding, 'chunked')
	repeated.add(.transfer_encoding, 'chunked')
	validate_transfer_encoding(repeated) or { return }
	assert false, 'accepted repeated transfer encoding'
}

fn test_read_request_body_bytes_with_nonpositive_length_is_noop() {
	mut source := VebHelpersEmptyReader{}
	mut body := strings.new_builder(0)
	mut buffer := []u8{}
	read_request_body_bytes(mut source, 0, mut body, mut buffer)!
	assert body.str() == ''
	assert buffer.len == 0
	read_request_body_bytes(mut source, -1, mut body, mut buffer)!
	assert body.str() == ''
}

fn test_ssl_request_keeps_first_segment_after_double_slash() {
	app := &VebHelpersApp{}
	mut routes := map[string]Route{}
	insert_route_metadata(mut routes, 'item', ['/items/:id', 'get'], ['id'], [.string_],
		veb_helpers_uneven_handler)!
	params := &SslRequestParams{
		global_app: app
		routes:     &routes
	}
	ctx := handle_ssl_request[VebHelpersApp, VebHelpersContext](http.Request{
		method: .get
		url:    '//items/42?q=test'
	}, params, none) or { panic('TLS rejected a request target starting with //') }
	assert ctx.res.body == 'args:42'
	assert ctx.query['q'] == 'test'
}

fn test_ssl_request_rejects_unparsable_url() {
	mut app := VebHelpersApp{}
	routes := map[string]Route{}
	params := &SslRequestParams{
		global_app: unsafe { voidptr(&app) }
		routes:     &routes
	}
	if _ := handle_ssl_request[VebHelpersApp, VebHelpersContext](http.Request{
		method: .get
		url:    '://bad'
	}, params, none) {
		assert false, 'an unparsable request URL must be rejected'
	}
}

fn test_ascii_case_comparison_and_connection_close_rules() {
	assert ascii_eq_ignore_case('Keep-Alive', 'keep-alive')
	assert ascii_eq_ignore_case('ABC', 'abc')
	assert ascii_eq_ignore_case('abc', 'ABC')
	assert !ascii_eq_ignore_case('abc', 'abd')
	assert !ascii_eq_ignore_case('abc', 'ab')
	assert !ascii_eq_ignore_case('', 'a')
	req := http.Request{
		version: .v1_1
		header:  http.new_header()
	}
	resp := http.Response{
		header: http.new_header()
	}
	assert should_close_connection(&req, &resp, false) == false
	assert should_close_connection(&req, &resp, true) == true
	resp_close := http.Response{
		header: http.new_header(key: .connection, value: 'CLOSE')
	}
	assert should_close_connection(&req, &resp_close, false) == true
	resp_keep := http.Response{
		header: http.new_header(key: .connection, value: 'Keep-Alive')
	}
	assert should_close_connection(&req, &resp_keep, false) == false
	req_close := http.Request{
		version: .v1_1
		header:  http.new_header(key: .connection, value: 'close')
	}
	assert should_close_connection(&req_close, &resp, false) == true
	old_req := http.Request{
		version: .v1_0
		header:  http.new_header()
	}
	assert should_close_connection(&old_req, &resp, false) == true
}

fn test_connection_options_in_lists_and_repeated_fields() {
	mut req := http.Request{ version: .v1_1, header: http.new_header() }
	req.header.add(.connection, 'keep-alive')
	req.header.add(.connection, 'TE, ClOsE')
	assert request_has_connection_close(req)
	assert should_close_connection(&req, &http.Response{}, false)
	resp := http.Response{ header: http.new_header(key: .connection, value: 'close, TE') }
	other := http.Request{
		version: .v1_1
		header:  http.new_header(
			key:   .connection
			value: 'x-close'
		)
	}
	assert !request_has_connection_close(other)
	assert should_close_connection(&other, &resp, false)
	old := http.Request{
		version: .v1_0
		header:  http.new_header(
			key:   .connection
			value: 'TE, keep-alive'
		)
	}
	assert !should_close_connection(&old, &http.Response{}, false)
}

fn test_route_path_matches_and_variadic_mismatch() {
	assert route_path_matches([], []) == true
	assert route_path_matches(['a'], ['a']) == true
	assert route_path_matches(['a'], ['b']) == false
	if _ := route_matches(['posts', '1', 'extra'], ['api', '...']) {
		assert false, 'a static prefix mismatch must not match a variadic route'
	}
}

fn test_resolve_static_file_rejects_missing_mime_and_wrong_host() {
	missing_mime := StaticHandler{
		static_files: {
			'/plain.unknown': '/tmp/plain.unknown'
		}
	}
	if _ := resolve_static_file(missing_mime, '', '/plain.unknown', '') {
		assert false, 'an unknown extension must not resolve without a MIME type'
	}
	hosted := StaticHandler{
		static_files: {
			'/app.txt': '/tmp/app.txt'
		}
		static_hosts: {
			'/app.txt': 'example.com'
		}
	}
	if _ := resolve_static_file(hosted, '', '/app.txt', 'other.com') {
		assert false, 'a static file registered for another host must not resolve'
	}
	resolved := resolve_static_file(hosted, '', '/app.txt', 'example.com') or {
		panic('expected the registered static file to resolve')
	}
	assert resolved.file_path == '/tmp/app.txt'
	assert resolved.mime_type == 'text/plain'
}

fn test_handle_route_warns_when_route_metadata_has_extra_parameters() {
	mut app := VebHelpersApp{}
	mut ctx := veb_helpers_new_ctx()
	routes := {
		'uneven': Route{
			methods:         [http.Method.get]
			path:            '/items/:id'
			words:           ['items', ':id']
			parameter_names: ['id', 'extra']
			parameter_kinds: [.string_, .string_]
			handler:         veb_helpers_uneven_handler
		}
	}
	url := urllib.parse('/items/42') or { panic(err) }
	handle_route[VebHelpersApp, VebHelpersContext](mut app, mut ctx, url, 'localhost', &routes)
	assert ctx.res.body == 'args:42'
}
