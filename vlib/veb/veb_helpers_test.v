// Coverage for the request, routing, and static helpers in `veb.v`.
//
// Every test drives the real helper rather than reimplementing it: URL and host
// parsing, framing and limit errors, connection persistence, route matching,
// static resolution, and context error state. The livereload events endpoint is
// covered in its `-d veb_livereload` test file.
module veb

import io
import net.http
import net.mbedtls
import net.openssl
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
	$if use_openssl ? {
		return RunParams{
			ssl_config: openssl.SSLConnectConfig{
				cert: cert
			}
		}
	} $else {
		return RunParams{
			ssl_config: mbedtls.SSLConnectConfig{
				cert: cert
			}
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

fn test_transfer_encoding_is_chunked_ignores_other_codings() {
	assert transfer_encoding_is_chunked(http.new_header()) == false
	assert transfer_encoding_is_chunked(http.new_header(key: .transfer_encoding, value: 'gzip')) == false
	assert transfer_encoding_is_chunked(http.new_header(
		key:   .transfer_encoding
		value: 'gzip, chunked'
	)) == true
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

fn test_request_host_name_handles_ipv6_and_unterminated_brackets() {
	assert request_host_name('') == ''
	assert request_host_name('example.com') == 'example.com'
	assert request_host_name('example.com:8080') == 'example.com'
	assert request_host_name('[::1]:8080') == '::1'
	assert request_host_name('[::1') == '[::1'
	assert request_host_name('::1') == '::1'
	assert request_host_name('2001:db8::1') == '2001:db8::1'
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

fn test_context_error_records_form_error() {
	mut ctx := veb_helpers_new_ctx()
	ctx.error('name is required')
	assert ctx.form_error == 'name is required'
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
