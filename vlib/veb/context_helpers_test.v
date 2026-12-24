// context_helpers_test.v - small Context helpers whose edge branches no
// other test in the tree reaches: the form error slot, cookie serialization
// guards, Host header parsing and the unpadded base64url validation the
// session cookie relies on.
module veb

import net.http
import os

fn test_context_error_records_the_form_error() {
	mut ctx := Context{}
	ctx.error('name is required')
	assert ctx.form_error == 'name is required'
	// A later send does not clear it: it is frontend state, not response state.
	ctx.text('ok')
	assert ctx.form_error == 'name is required'
}

fn test_set_cookie_writes_a_valid_cookie() {
	mut ctx := Context{}
	ctx.set_cookie(http.Cookie{
		name:  'session'
		value: 'abc'
	})
	assert ctx.res.header.values(.set_cookie) == ['session=abc']
}

fn test_set_cookie_drops_a_cookie_with_an_invalid_name() {
	mut ctx := Context{}
	// A name with a space is not an RFC 9110 token, so http.Cookie.str()
	// returns '' and veb must not write a Set-Cookie header for it.
	ctx.set_cookie(http.Cookie{
		name:  'bad name'
		value: 'abc'
	})
	assert !ctx.res.header.contains(.set_cookie)
}

fn test_request_host_name_parses_the_host_header() {
	assert request_host_name('') == ''
	assert request_host_name('example.com') == 'example.com'
	assert request_host_name('example.com:8080') == 'example.com'
	// Bracket forms are IPv6 literals, with or without a port.
	assert request_host_name('[::1]') == '::1'
	assert request_host_name('[::1]:8080') == '::1'
	// An unterminated bracket is returned unchanged.
	assert request_host_name('[::1') == '[::1'
	// A bare IPv6 address keeps its colons: only a single trailing port is cut.
	assert request_host_name('::1') == '::1'
	assert request_host_name('2001:db8::1') == '2001:db8::1'
}

fn test_file_uses_a_custom_mime_type_from_the_context_map() {
	path := os.join_path(os.vtmp_dir(), 'veb_custom_mime_${os.getpid()}.vebx')
	os.write_file(path, 'body') or { panic(err) }
	defer {
		os.rm(path) or {}
	}
	mut ctx := Context{
		custom_mime_types: {
			'.vebx': 'application/x-veb'
		}
	}
	ctx.file(path)
	assert ctx.res.header.get(.content_type) or { '' } == 'application/x-veb'
}

struct MultiValueHeaderContext {
	Context
}

@[heap]
struct MultiValueHeaderApp {
	Middleware[MultiValueHeaderContext]
}

@['/multi'; get]
fn (app &MultiValueHeaderApp) multi(mut ctx MultiValueHeaderContext) Result {
	ctx.res.header.add(.vary, 'Origin')
	ctx.res.header.add(.vary, 'Accept-Language')
	ctx.res.header.set(.content_type, 'text/x-handler')
	return ctx.text('handler')
}

fn replace_multi_value_response(mut ctx MultiValueHeaderContext) bool {
	ctx.text('replacement')
	return false
}

fn test_after_middleware_replacement_drops_stale_multi_value_headers() {
	mut app := &MultiValueHeaderApp{}
	app.use(handler: replace_multi_value_response, after: true)
	routes := generate_routes[MultiValueHeaderApp, MultiValueHeaderContext](app) or {
		panic(err)
	}
	completed := handle_request_and_route[MultiValueHeaderApp, MultiValueHeaderContext](mut app,
		http.Request{
			method: .get
			url:    '/multi'
			header: http.new_header_from_map({
				http.CommonHeader.host: 'localhost'
			})
		}, 0, RequestParams{ routes: &routes })
	assert completed.res.body == 'replacement'
	// The handler's Vary values are stale representation headers of the
	// superseded response; the replacement must not inherit them.
	assert completed.res.header.values(.vary).len == 0
	assert completed.res.header.get(.content_type) or { '' } == 'text/plain'
}

fn test_session_base64url_validation() {
	assert is_base64url_string('abcDEF012_-') == true
	assert is_base64url_string('') == false
	// Padding is not produced by the encoder and must not be accepted.
	assert is_base64url_string('abc=') == false
	// Characters outside the URL alphabet would be silently remapped by the
	// standard decoder, so they are rejected before decoding.
	assert is_base64url_string('abc+def') == false
	assert is_base64url_string('abc.def') == false
	if _ := decode_base64url('abc+def') {
		assert false, 'invalid base64url must not decode'
	}
	if _ := decode_base64url_str('') {
		assert false, 'an empty base64url string must not decode'
	}
}
