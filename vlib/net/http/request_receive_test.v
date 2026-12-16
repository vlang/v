module http

import strings
import net
import compress.zlib
import compress.gzip
import compress.brotli
import io

// A field value can not contain CR, LF or NUL (RFC 9110 section 5.5): written
// as they are, they end the field line. These tests cover every way a value
// gets into a `Header`, what the request and response writers send, and what
// the parsers accept.

// forbidden_bytes are the bytes that are kept out of a field value.
const forbidden_bytes = [u8(`\r`), `\n`, 0]

// allowed_bytes stay as they are: TAB, the other control bytes, which a
// recipient may keep, DEL, and obs-text. 0x8a, 0x8d and 0x80 are LF, CR and
// NUL with the high bit set.
const allowed_bytes = [u8(`\t`), 0x01, 0x0b, 0x0c, 0x0e, 0x1f, ` `, `a`, 0x7f, 0x80, 0x8a, 0x8d,
	0xc3, 0xff]

// with_byte returns `prefix`, the byte `b`, and `suffix`.
fn with_byte(prefix string, b u8, suffix string) string {
	mut bytes := prefix.bytes()
	bytes << b
	bytes << suffix.bytes()
	return bytes.bytestr()
}

// byte_name returns the name that `HeaderValueError.msg` uses for `b`.
fn byte_name(b u8) string {
	return match b {
		`\r` { 'CR' }
		`\n` { 'LF' }
		else { 'NUL' }
	}
}

// assert_value_error checks that `err` is the error for the byte `b` in a value of `key`.
fn assert_value_error(err IError, key string, b u8) {
	assert err is HeaderValueError, err.msg()
	if err is HeaderValueError {
		assert err.header == key
		assert err.invalid_char == b
	}
	assert err.msg() == "Invalid header value for '${key}': it contains ${byte_name(b)}"
}

struct StringReader {
	text string
mut:
	place int
}

fn (mut s StringReader) read(mut buf []u8) !int {
	if s.place >= s.text.len {
		return io.Eof{}
	}
	end := if s.place + 100 >= s.text.len { s.text.len } else { s.place + 100 }
	n := copy(mut buf, s.text[s.place..end].bytes())
	s.place += n
	return n
}

// buffered returns a reader of the raw message `s`.
fn buffered(s string) &io.BufferedReader {
	return io.new_buffered_reader(
		reader: &StringReader{
			text: s
		}
	)
}

fn test_crlf_nul_index_reports_expected_position() {
	mut bytes := forbidden_bytes.clone()
	bytes << allowed_bytes
	// every length around the 8 byte words of the scan, every position, and
	// fillers that are below, at and above the 0x0e threshold of a word
	for filler in [u8(`x`), `\t`, 0x0e, 0x8d, 0xff] {
		for len in 0 .. 34 {
			mut value := []u8{len: len, init: filler}
			assert header_value_crlf_nul_index(value.bytestr()) == -1, '${filler} x ${len}'
			for pos in 0 .. len {
				for b in bytes {
					value[pos] = b
					s := value.bytestr()
					expected := if b in forbidden_bytes { pos } else { -1 }
					assert header_value_crlf_nul_index(s) == expected, '${s.bytes()}'
					value[pos] = filler
				}
			}
		}
	}
	// the first of several is reported
	assert header_value_crlf_nul_index('0123456789\n123456789\r1234\x00') == 10
	assert header_value_crlf_nul_index('\ta\tb\tc\td\te\tf\tg\th\r') == 16
}

fn test_writers_without_a_result_replace_cr_lf_and_nul_with_a_space() {
	for b in forbidden_bytes {
		bad := with_byte('a', b, 'X-Injected: 1')
		want := 'a X-Injected: 1'

		mut added := new_header()
		added.add(.location, bad)
		assert added.values(.location) == [want]

		mut set := new_header()
		set.set(.location, bad)
		assert set.values(.location) == [want]
		// a value that replaces another one
		set.set(.location, with_byte('b', b, ''))
		assert set.values(.location) == ['b ']

		assert new_header(key: .location, value: bad).values(.location) == [want]
		assert new_header(HeaderConfig{.accept, 'x'}, HeaderConfig{.location, bad}).values(.location) == [
			want,
		]
		assert new_header_from_map({
			CommonHeader.location: bad
		}).values(.location) == [want]

		mut mapped := new_header()
		mapped.add_map({
			CommonHeader.location: bad
		})
		assert mapped.values(.location) == [want]

		mut req := Request{}
		req.add_header(.location, bad)
		assert req.header.values(.location) == [want]

		for h in [added, set, mapped, req.header] {
			rendered := h.render()
			assert rendered.count('\n') == 1, rendered.bytes().str()
			assert !rendered.contains('\0')
			assert !rendered.contains('\nX-Injected')
		}
	}
	// every forbidden byte of a value is replaced, wherever it is
	mut h := new_header()
	h.add(.location, '\r\n/next\r\nSet-Cookie: sid=1\r\n\r\n<html>\x00\n')
	assert h.values(.location) == ['  /next  Set-Cookie: sid=1    <html>  ']
}

fn test_join_replaces_cr_lf_and_nul_with_a_space() {
	// Only a Header that was not filled by its own methods can hold such a
	// value. join must neither copy it nor panic on it.
	mut other := new_header(key: .accept, value: 'x')
	other.data[0] = HeaderKV{'X-Raw', 'a\r\nX-Injected: 1\x00'}
	joined := new_header(key: .accept, value: 'y').join(other)
	assert joined.custom_values('X-Raw') == ['a  X-Injected: 1 ']
	assert joined.values(.accept) == ['y']
}

fn test_writers_with_a_result_reject_cr_lf_and_nul() {
	for b in forbidden_bytes {
		for bad in [with_byte('a', b, 'X-Injected: 1'), with_byte('', b, ''),
			with_byte('0123456789abcdef', b, ''), with_byte('', b, '0123456789abcdef')] {
			mut h := new_header(key: .accept, value: 'x')
			h.add_custom('X-Old', 'old')!
			before := h.render()

			h.add_custom('X-Foo', bad) or { assert_value_error(err, 'X-Foo', b) }
			assert !h.contains_custom('X-Foo')

			h.set_custom('X-Foo', bad) or { assert_value_error(err, 'X-Foo', b) }
			assert !h.contains_custom('X-Foo')
			// the value that is present stays
			h.set_custom('X-Old', bad) or { assert_value_error(err, 'X-Old', b) }
			assert h.custom_values('X-Old') == ['old']

			h.add_custom_map({
				'X-Foo': bad
			}) or { assert_value_error(err, 'X-Foo', b) }
			assert h.render() == before

			if created := new_custom_header_from_map({
				'X-Foo': bad
			})
			{
				assert false, 'should have failed, got ${created.render().bytes()}'
			} else {
				assert_value_error(err, 'X-Foo', b)
			}

			mut req := Request{}
			req.add_custom_header('X-Foo', bad) or { assert_value_error(err, 'X-Foo', b) }
			assert req.header.keys() == []
		}
	}
}

fn test_the_error_names_the_field_and_the_byte_but_not_the_value() {
	mut h := new_header()
	mut failed := false
	h.add_custom('Authorization', 'Bearer s3cr3t-token\n') or {
		assert_value_error(err, 'Authorization', `\n`)
		assert !err.msg().contains('s3cr3t')
		failed = true
	}
	assert failed
	// the first forbidden byte is the one that is reported
	h.set_custom('X-Foo', with_byte('a', 0, 'b\rc\n')) or { assert_value_error(err, 'X-Foo', 0) }
	assert h.keys() == []
}

fn test_other_bytes_are_stored_and_rendered_as_they_are() {
	mut values := ['', ' ', 'text/html; charset=utf-8', '  leading and trailing \t ',
		'Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36', 'h\xc3\xa9llo w\xf6rld \xff',
		'col1\tcol2\tcol3']
	for b in allowed_bytes {
		values << with_byte('a', b, 'b')
		values << with_byte('0123456789abcdef', b, '0123456789abcdef')
	}
	for value in values {
		// The SP and HTAB around a value are stored, but not written, see
		// header_render_trim_test.v. Inside a value they are written.
		wire := value.trim(' \t')
		mut h := new_header()
		h.add(.location, value)
		h.set(.etag, value)
		h.set(.etag, value)
		h.add_custom('X-Foo', value)!
		h.set_custom('X-Bar', value)!
		h.set_custom('X-Bar', value)!
		assert h.values(.location) == [value]
		assert h.values(.etag) == [value]
		assert h.custom_values('X-Foo') == [value]
		assert h.custom_values('X-Bar') == [value]
		assert h.render() == 'Location: ${wire}\r\nETag: ${wire}\r\nX-Foo: ${wire}\r\nX-Bar: ${wire}\r\n'
		assert new_header().join(h).render() == h.render()
		assert new_header(key: .location, value: value).render() == 'Location: ${wire}\r\n'
		assert new_custom_header_from_map({
			'X-Foo': value
		})!.render() == 'X-Foo: ${wire}\r\n'
	}
}

fn test_a_response_can_not_be_split_through_a_header_value() {
	mut resp := new_response(
		status: .found
		header: new_header(key: .location, value: '/next\r\nSet-Cookie: sid=1\r\n\r\n<html>')
		body:   'body'
	)
	resp.header.set(.content_type, 'text/plain\nX-Injected: 1')
	resp.header.add(.vary, 'Origin\rX-Injected: 2')
	resp.header.add(.etag, with_byte('a', 0, 'b'))
	expected := 'HTTP/1.1 302 Found\r\n' + 'Location: /next  Set-Cookie: sid=1    <html>\r\n' +
		'Content-Length: 4\r\n' + 'Content-Type: text/plain X-Injected: 1\r\n' +
		'Vary: Origin X-Injected: 2\r\n' + 'ETag: a b\r\n' + '\r\n' + 'body'
	assert resp.bytestr() == expected
	assert resp.bytes().bytestr() == expected
	mut sb := []u8{}
	resp.write_to(mut sb)
	assert sb.bytestr() == expected
	// what a client reads back is one response with these fields
	parsed := parse_response(expected)!
	assert parsed.header.keys() == ['Location', 'Content-Length', 'Content-Type', 'Vary', 'ETag']
	assert parsed.body == 'body'
}

fn test_a_request_can_not_be_split_through_a_header_value() {
	for b in forbidden_bytes {
		sep := b.ascii_str()
		mut req := Request{}
		req.header.add(.referer, 'a${sep}X-Injected: 1')
		req.header.set(.accept, '*/*${sep}${sep}GET /admin HTTP/1.1')
		req.header.add_custom('X-Rejected', 'a${sep}b') or { assert_value_error(err, 'X-Rejected', b) }
		raw := req.build_request_headers(.get, 'example.com', 80, '/x')!
		assert raw == 'GET /x HTTP/1.1\r\n' + 'Host: example.com\r\n' +
			'User-Agent: v.http\r\n' + 'Content-Length: 0\r\n' +
			'Referer: a X-Injected: 1\r\n' + 'Accept: */*  GET /admin HTTP/1.1\r\n' +
			'Connection: close\r\n' + '\r\n', raw.bytes().str()
		// the keep-alive form that the connection pool sends
		pooled := req.build_request_headers_opts(.get, 'example.com', 80, 80, '/x', '', req.header,
			false)!
		assert pooled == raw.replace('Connection: close\r\n', '')
	}
}

fn test_do_rejects_a_user_agent_with_cr_lf_or_nul() {
	// user_agent is written as a field value without being stored in a Header.
	// The request fails before a connection is opened, whatever the protocol.
	for b in forbidden_bytes {
		for enable_http2 in [false, true] {
			url := if enable_http2 { 'https://127.0.0.1:1/' } else { 'http://127.0.0.1:1/' }
			user_agent := with_byte('v.http', b, 'X-Injected: 1')
			req := Request{
				url:          url
				user_agent:   user_agent
				enable_http2: enable_http2
			}
			if resp := req.do() {
				assert false, 'sent, and got ${resp.status_code}'
			} else {
				assert_value_error(err, 'User-Agent', b)
			}
			if resp := fetch(url: url, user_agent: user_agent, enable_http2: enable_http2) {
				assert false, 'sent, and got ${resp.status_code}'
			} else {
				assert_value_error(err, 'User-Agent', b)
			}
		}
	}
}

fn test_an_explicit_cookie_value_can_not_split_a_request() {
	for b in forbidden_bytes {
		sep := b.ascii_str()
		// Cookie fields are not written by the loop that writes the other
		// fields, so what they send is checked on its own.
		mut req := Request{}
		req.header.add(.cookie, 'a=1${sep}X-Injected: 1')
		assert req.cookie_header_value() == 'a=1 X-Injected: 1'
		raw := req.build_request_headers(.get, 'example.com', 80, '/')!
		assert raw == 'GET / HTTP/1.1\r\n' + 'Host: example.com\r\n' + 'User-Agent: v.http\r\n' +
			'Content-Length: 0\r\n' + 'Cookie: a=1 X-Injected: 1\r\n' + 'Connection: close\r\n' +
			'\r\n', raw.bytes().str()

		mut rejected := Request{}
		rejected.header.add_custom('Cookie', 'a=1${sep}X-Injected: 1') or {
			assert_value_error(err, 'Cookie', b)
		}
		rejected.header.set_custom('cookie', 'a=1${sep}X-Injected: 1') or {
			assert_value_error(err, 'cookie', b)
		}
		assert rejected.cookie_header_value() == ''
		assert rejected.build_request_headers(.get, 'example.com', 80, '/')! == 'GET / HTTP/1.1\r\n' +
			'Host: example.com\r\n' + 'User-Agent: v.http\r\n' + 'Content-Length: 0\r\n' +
			'Connection: close\r\n' + '\r\n'
	}
}

fn test_an_http2_request_has_no_cr_lf_or_nul_in_a_field_value() {
	for b in forbidden_bytes {
		sep := b.ascii_str()
		req := Request{}
		mut header := new_header(key: .referer, value: 'a${sep}b')
		header.add(.cookie, 'c=1${sep}d')
		header.set(.host, 'example.org${sep}')
		h2req := req.to_h2_request(.get, 'example.com', '/', '', header)
		assert h2req.authority == 'example.org'
		assert h2req.headers.any(it.name == 'referer' && it.value == 'a b')
		assert h2req.headers.any(it.name == 'cookie' && it.value == 'c=1 d')
		for f in h2req.headers {
			assert header_value_crlf_nul_index(f.value) == -1, '${f.name}: ${f.value.bytes()}'
		}
	}
}

fn test_parsers_reject_a_field_value_with_a_bare_cr_or_a_nul() {
	// A line ends at LF, so LF is never part of a value that a parser sees.
	for b in [u8(`\r`), 0] {
		for value in [with_byte('a', b, 'b'), with_byte('a', b, ''),
			with_byte('0123456789abcdef', b, '0123456789abcdef')] {
			raw := 'GET /x HTTP/1.1\r\nHost: example.com\r\nX-Foo: ${value}\r\nX-After: 1\r\n\r\n'
			mut r := buffered(raw)
			if req := parse_request(mut r) {
				assert false, 'parse_request accepted ${req.header.render().bytes()}'
			} else {
				assert_value_error(err, 'X-Foo', b)
			}
			mut r2 := buffered(raw)
			if req := parse_request_head(mut r2) {
				assert false, 'parse_request_head accepted ${req.header.render().bytes()}'
			} else {
				assert_value_error(err, 'X-Foo', b)
			}
			if req := parse_request_head_str(raw) {
				assert false, 'parse_request_head_str accepted ${req.header.render().bytes()}'
			} else {
				assert_value_error(err, 'X-Foo', b)
			}
			if req := parse_request_str(raw) {
				assert false, 'parse_request_str accepted ${req.header.render().bytes()}'
			} else {
				assert_value_error(err, 'X-Foo', b)
			}
		}
	}
	// A leading NUL is not skipped the way leading whitespace is.
	if req := parse_request_head_str('GET / HTTP/1.1\r\nX-Foo: ${with_byte('', 0, 'ab')}\r\n\r\n') {
		assert false, 'parse_request_head_str accepted ${req.header.render().bytes()}'
	} else {
		assert_value_error(err, 'X-Foo', 0)
	}
	// The response parser ends a line at a bare CR as well, so only NUL can
	// reach a value there.
	for value in [with_byte('a', 0, 'b'), with_byte('', 0, 'ab'), with_byte('ab', 0, ''),
		with_byte('0123456789abcdef', 0, '0123456789abcdef')] {
		raw := 'HTTP/1.1 200 OK\r\nX-Foo: ${value}\r\nContent-Length: 0\r\n\r\n'
		if resp := parse_response(raw) {
			assert false, 'parse_response accepted ${resp.header.render().bytes()}'
		} else {
			assert_value_error(err, 'X-Foo', 0)
		}
		if h := parse_headers('X-Foo: ${value}\r\n') {
			assert false, 'parse_headers accepted ${h.render().bytes()}'
		} else {
			assert_value_error(err, 'X-Foo', 0)
		}
	}
	if resp := parse_response('HTTP/1.1 200 OK\r\nX-Foo: a\rb\r\nContent-Length: 0\r\n\r\n') {
		assert false, 'parse_response accepted ${resp.header.render().bytes()}'
	}
}

fn test_parsers_keep_the_other_bytes_of_a_field_value() {
	for b in allowed_bytes {
		value := with_byte('a', b, 'b')
		raw := 'GET /x HTTP/1.1\r\nHost: example.com\r\nX-Foo: ${value}\r\nX-After: 1\r\n\r\n'
		mut r := buffered(raw)
		assert parse_request(mut r)!.header.custom_values('X-Foo') == [value]
		assert parse_request_head_str(raw)!.header.custom_values('X-Foo') == [value]
		assert parse_request_str(raw)!.header.custom_values('X-After') == ['1']
		resp := parse_response('HTTP/1.1 200 OK\r\nX-Foo: ${value}\r\nContent-Length: 0\r\n\r\n')!
		assert resp.header.custom_values('X-Foo') == [value]
	}
}

struct DummyHandler {}

fn (d DummyHandler) handle(req Request) Response {
	mut r := Response{}
	r.body = req.url
	return r
}

fn test_redirect() {
	for code in [301, 302, 303, 307, 308] {
		r := redirect('/foo?next=%2Fbar', code)
		assert r.status_code == code
		assert r.http_version == '1.1'
		assert (r.header.get(.location) or { '' }) == '/foo?next=%2Fbar'
		assert (r.header.get(.content_length) or { '' }) == '0'
		parsed := (parse_response(r.bytestr()) or { panic(err) })
		assert parsed.status_code == code
		assert parsed.body == ''
	}
}

fn test_not_found() {
	r := not_found()
	assert r.status_code == 404
	assert r.body == '404 page not found'
	assert (r.header.get(.content_type) or { '' }) == 'text/plain; charset=utf-8'
	assert (r.header.get(.x_content_type_options) or { '' }) == 'nosniff'
	assert (r.header.get(.content_length) or { '' }) == r.body.len.str()
	assert (parse_response(r.bytestr()) or { panic(err) }).status_code == 404
}

fn test_error_response() {
	r := error_response('boom', 500)
	assert r.status_code == 500
	assert r.body == 'boom'
	assert r.http_version == '1.1'
	assert (r.header.get(.content_type) or { '' }) == 'text/plain; charset=utf-8'
	assert (r.header.get(.x_content_type_options) or { '' }) == 'nosniff'
	assert (r.header.get(.content_length) or { '' }) == '4'
}

fn test_response_helpers_preserve_unassigned_status_codes() {
	for r in [redirect('/next', 399), error_response('custom failure', 599)] {
		assert r.status_code in [399, 599]
		assert r.status_msg == ''
		assert (parse_response(r.bytestr()) or { panic(err) }).status_code == r.status_code
	}
}

fn test_error_response_preserves_body_and_counts_bytes() {
	for body in ['', 'échec\n<failure>'] {
		r := error_response(body, 400)
		assert r.body == body
		assert (r.header.get(.content_length) or { '' }) == body.len.str()
		assert (parse_response(r.bytestr()) or { panic(err) }).body == body
	}
}

fn test_strip_prefix() {
	mut h := strip_prefix('/api', DummyHandler{})
	resp := h.handle(new_request(.get, '/api/foo', ''))
	assert resp.body == '/foo?'
	resp2 := h.handle(new_request(.get, '/other', ''))
	assert resp2.status_code == 404
}

fn test_strip_prefix_preserves_query_and_escaped_suffix() {
	mut h := strip_prefix('/api', DummyHandler{})
	req := Request{
		url: '/api/a%2Fb?next=/api&x=%2F'
	}
	assert h.handle(req).body == '/a%2Fb?next=/api&x=%2F'
	assert req.url == '/api/a%2Fb?next=/api&x=%2F'
}

fn test_strip_prefix_matches_path_of_absolute_url() {
	mut h := strip_prefix('/api', DummyHandler{})
	assert h.handle(Request{ url: 'https://example.com/api/foo?x=1' }).body == 'https://example.com/foo?x=1'
}

fn test_strip_prefix_treats_leading_double_slash_as_request_path() {
	mut h := strip_prefix('//api', DummyHandler{})
	assert h.handle(Request{ url: '//api/foo?x=1' }).body == '/foo?x=1'
	mut slash := strip_prefix('/', DummyHandler{})
	assert slash.handle(Request{ url: '//foo' }).body == '/foo'
}

fn test_strip_prefix_normalizes_empty_path() {
	mut h := strip_prefix('/api', DummyHandler{})
	for url in ['/api', '/api?', '/api?x=1'] {
		assert h.handle(Request{ url: url }).body == '/' + url['/api'.len..]
	}
}

fn test_strip_prefix_does_not_match_query_or_escaped_prefix() {
	mut h := strip_prefix('/api', DummyHandler{})
	for url in ['/other?next=/api', '/%61pi/foo', '/api%2Ffoo', '/api/%zz'] {
		if url == '/api%2Ffoo' {
			// The prefix itself is literal; an escaped slash in the suffix is retained.
			assert h.handle(Request{ url: url }).body == '%2Ffoo'
		} else {
			assert h.handle(Request{ url: url }).status_code == 404
		}
	}
	mut query_prefix := strip_prefix('/api?x=', DummyHandler{})
	assert query_prefix.handle(Request{ url: '/api?x=1' }).status_code == 404
}

fn test_strip_prefix_empty_prefix_preserves_request() {
	mut h := strip_prefix('', DummyHandler{})
	for url in ['', '/?x=1', '/%zz', 'https://example.com/'] {
		assert h.handle(Request{ url: url }).body == url
	}
}

struct PrefixCountingHandler {
mut:
	calls int
}

fn (mut h PrefixCountingHandler) handle(req Request) Response {
	h.calls++
	return new_response(body: '${h.calls}:${req.method}:${req.data}:${req.url}')
}

fn test_strip_prefix_calls_mutable_handler_only_for_matches() {
	mut h := strip_prefix('/api', PrefixCountingHandler{})
	assert h.handle(Request{ url: '/outside' }).status_code == 404
	for call in 1 .. 3 {
		resp := h.handle(Request{ method: .post, data: 'payload', url: '/api/foo' })
		assert resp.body == '${call}:POST:payload:/foo'
	}
}

fn test_dump_request_without_body() {
	req := new_request(.get, 'http://example.com/foo', '')
	d := dump_request(req, false)
	assert d.contains('GET ')
	assert d.contains('HTTP/1.1')
}

fn test_dump_request_with_body() {
	req := new_request(.post, 'http://example.com/foo', 'hello')
	d := dump_request(req, true)
	assert d.contains('hello')
}

fn test_dump_response_without_body() {
	mut resp := Response{ status_code: 200, status_msg: 'OK', http_version: '1.1' }
	resp.header.add(.content_type, 'text/plain')
	d := dump_response(resp, false)
	assert d.contains('200 OK')
	assert !d.contains('hello')
}

fn test_dump_response_with_body() {
	mut resp := Response{ status_code: 200, status_msg: 'OK', http_version: '1.1', body: 'hello' }
	resp.header.add(.content_type, 'text/plain')
	d := dump_response(resp, true)
	assert d.contains('hello')
}

fn test_dump_request_preserves_exact_body_bytes() {
	for data in ['', 'hello', 'hello\n', 'hello\r\n', [u8(0), 0xff, 13, 10, 1].bytestr()] {
		req := Request{
			method: .post
			url:    '/upload?q=1'
			data:   data
		}
		prefix := 'POST /upload?q=1 HTTP/1.1\r\n\r\n'
		assert dump_request(req, true) == prefix + data
		assert dump_request(req, false) == prefix
		assert req.data == data
	}
}

fn test_dump_request_uses_stored_url_and_default_target() {
	assert dump_request(Request{}, false) == 'GET / HTTP/1.1\r\n\r\n'
	req := Request{
		url:     'https://example.com/path?q=1'
		version: .v1_0
	}
	assert dump_request(req, false) == 'GET https://example.com/path?q=1 HTTP/1.0\r\n\r\n'
}

fn test_dump_request_headers_follow_selected_version() {
	mut req := Request{
		url:     '/'
		version: .v2_0
	}
	req.header.add_custom('X-Value', ' \tfirst\t ') or { panic(err) }
	req.header.add_custom('X-Value', 'second') or { panic(err) }
	assert dump_request(req, false) == 'GET / HTTP/2.0\r\nx-value: first\r\nx-value: second\r\n\r\n'
	assert req.header.get_custom('X-Value') or { '' } == ' \tfirst\t '
}

fn test_dump_response_body_switch_preserves_header_prefix() {
	for version in ['1.0', '1.1', '2.0'] {
		for reason in ['', 'Custom status'] {
			mut resp := Response{
				http_version: version
				status_code:  299
				status_msg:   reason
				body:         'hello\x00\xff'
			}
			resp.header.add(.content_length, resp.body.len.str())
			resp.header.add_custom('X-Value', ' \tfirst\t ') or { panic(err) }
			resp.header.add_custom('X-Value', 'second') or { panic(err) }
			with_body := dump_response(resp, true)
			without_body := dump_response(resp, false)
			assert with_body == resp.bytestr()
			assert without_body + resp.body == with_body
			assert without_body.starts_with('HTTP/${version} 299 ${reason}\r\n')
			assert without_body.ends_with('\r\n\r\n')
			assert resp.body == 'hello\x00\xff'
			assert resp.header.get_custom('X-Value') or { '' } == ' \tfirst\t '
		}
	}
}

fn test_dump_response_exact_output() {
	resp := Response{
		http_version: '1.1'
		status_code:  200
		status_msg:   'OK'
		header:       new_header(key: .content_length, value: '5')
		body:         'hello'
	}
	prefix := 'HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\n'
	assert dump_response(resp, false) == prefix
	assert dump_response(resp, true) == prefix + 'hello'
}

fn receive_all_data_timeout_cb(_ voidptr, _ &u8, _ int) !int {
	return error_with_code('read timed out', net.err_timed_out_code)
}

fn receive_all_data_eof_cb(_ voidptr, _ &u8, _ int) !int {
	return io.Eof{}
}

struct ReceiveAllDataFixture {
	parts []string
mut:
	index int
}

fn receive_all_data_fixture_cb(con voidptr, buf &u8, bufsize int) !int {
	mut fixture := unsafe { &ReceiveAllDataFixture(con) }
	if fixture.index >= fixture.parts.len {
		return io.Eof{}
	}
	part := fixture.parts[fixture.index]
	fixture.index++
	assert part.len <= bufsize
	mut out := unsafe { buf.vbytes(bufsize) }
	return copy(mut out, part)
}

struct ProgressBodyCapture {
mut:
	data     []u8
	reads    []u64
	expected []u64
	statuses []int
}

fn receive_all_data_progress_body_cb(request &Request, chunk []u8, body_so_far u64, expected_size u64, status_code int) ! {
	mut capture := unsafe { &ProgressBodyCapture(request.user_ptr) }
	capture.data << chunk
	capture.reads << body_so_far
	capture.expected << expected_size
	capture.statuses << status_code
}

fn test_receive_all_data_from_cb_in_builder_propagates_non_eof_errors() {
	mut req := Request{}
	mut content := strings.new_builder(64)
	req.receive_all_data_from_cb_in_builder(mut content, unsafe { nil },
		receive_all_data_timeout_cb) or {
		assert err.code() == net.err_timed_out_code
		return
	}
	panic('expected a timeout error')
}

fn test_receive_all_data_skips_interim_responses_across_reads() {
	mut fixture := ReceiveAllDataFixture{
		parts: [
			'HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 102 Processing\r\n\r\n',
			'HTTP/1.1 103 Early',
			' Hints\r\n\r\nHTT',
			'P/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhello',
		]
	}
	req := Request{}
	mut content := strings.new_builder(64)
	info := req.receive_all_data_from_cb_in_builder(mut content, voidptr(&fixture),
		receive_all_data_fixture_cb)!
	resp := parse_received_response(content.str(), info)!
	assert resp.status_code == 200
	assert resp.body == 'hello'
}

fn test_receive_all_data_from_cb_in_builder_stops_on_eof() {
	mut req := Request{}
	mut content := strings.new_builder(64)
	req.receive_all_data_from_cb_in_builder(mut content, unsafe { nil }, receive_all_data_eof_cb) or {
		panic('unexpected error: ${err}')
	}
	assert content.str() == ''
}

fn test_receive_all_data_from_cb_in_builder_dechunks_progress_body_and_parses_truncated_chunked_response() {
	parts := [
		'HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nContent-Type: text/plain\r\n\r\n4\r\nWi',
		'ki\r\n6',
		'\r\nped',
		'ia!\r\n0\r',
		'\n\r\n',
	]
	mut fixture := ReceiveAllDataFixture{
		parts: parts
	}
	mut capture := ProgressBodyCapture{}
	mut req := Request{
		on_progress_body:   receive_all_data_progress_body_cb
		stop_copying_limit: 6
		user_ptr:           voidptr(&capture)
	}
	mut content := strings.new_builder(64)
	response_info := req.receive_all_data_from_cb_in_builder(mut content, voidptr(&fixture),
		receive_all_data_fixture_cb)!
	assert response_info.is_chunked_transfer
	assert response_info.has_truncated_body
	assert capture.data.bytestr() == 'Wikipedia!'
	assert capture.reads == [u64(2), 4, 7, 10]
	assert capture.expected == [u64(0), 0, 0, 0]
	assert capture.statuses == [200, 200, 200, 200]
	resp := parse_received_response(content.str(), response_info)!
	assert resp.status_code == 200
	assert resp.body == 'Wikipe'
}

fn test_receive_all_data_from_cb_in_builder_errors_on_premature_eof_with_content_length() {
	mut fixture := ReceiveAllDataFixture{
		parts: [
			'HTTP/1.1 200 OK\r\nContent-Length: 10\r\nContent-Type: text/plain\r\n\r\nhello',
		]
	}
	mut req := Request{}
	mut content := strings.new_builder(64)
	req.receive_all_data_from_cb_in_builder(mut content, voidptr(&fixture),
		receive_all_data_fixture_cb) or {
		assert err.msg().contains('response body ended early')
		assert err.msg().contains('5 of 10 bytes')
		return
	}
	panic('expected an early EOF error for a truncated fixed-length response')
}

fn test_receive_all_data_from_cb_in_builder_errors_on_incomplete_chunked_response() {
	mut fixture := ReceiveAllDataFixture{
		parts: [
			'HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nContent-Type: text/plain\r\n\r\n4\r\nWi',
			'ki\r\n6\r\nped',
		]
	}
	mut req := Request{}
	mut content := strings.new_builder(64)
	req.receive_all_data_from_cb_in_builder(mut content, voidptr(&fixture),
		receive_all_data_fixture_cb) or {
		assert err.msg() == 'http.request: incomplete chunked response'
		return
	}
	panic('expected an early EOF error for an incomplete chunked response')
}

fn test_receive_all_data_copy_limit_preserves_headers_and_caps_body() {
	body := u8(`x`).repeat(200_000)
	body_bytes := body.bytes()
	headers := 'HTTP/1.1 200 OK\r\nContent-Length: ${body.len}\r\nContent-Type: text/plain\r\n\r\n'
	mut body_parts := []string{}
	for offset := 1024; offset < body.len; offset += 16000 {
		end := if offset + 16000 < body.len { offset + 16000 } else { body.len }
		body_parts << body[offset..end]
	}
	for split_headers in [false, true] {
		mut parts := if split_headers {
			[headers[..headers.len - 2], headers[headers.len - 2..] + body[..1024]]
		} else {
			[headers + body[..1024]]
		}
		parts << body_parts
		for limit in [i64(-1), 0, 1, 8192, 16384, 32768, 50000, 100000, 150000, 200000, 250000] {
			mut fixture := ReceiveAllDataFixture{ parts: parts }
			mut capture := ProgressBodyCapture{}
			mut req := Request{ stop_copying_limit: limit, on_progress_body: receive_all_data_progress_body_cb, user_ptr: voidptr(&capture) }
			mut content := strings.new_builder(64)
			info := req.receive_all_data_from_cb_in_builder(mut content, voidptr(&fixture), receive_all_data_fixture_cb)!
			resp := parse_received_response(content.str(), info)!
			expected_len := if limit <= 0 || limit > body.len { body.len } else { int(limit) }
			assert resp.status_code == 200
			assert (resp.header.get(.content_type) or { '' }) == 'text/plain'
			assert resp.body.len == expected_len && body.starts_with(resp.body)
			assert capture.data == body_bytes
			assert capture.reads.last() == u64(body.len)
			assert info.reusable
			assert info.has_truncated_body == (expected_len < body.len)
		}
	}
}

fn test_receive_all_data_chunked_copy_limit_counts_decoded_bytes() {
	for limit in [i64(-1), 0, 1, 6, 10, 100] {
		mut fixture := ReceiveAllDataFixture{
			parts: ['HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWiki\r\n',
				'6\r\npedia!\r\n0\r\n\r\n']
		}
		mut req := Request{ stop_copying_limit: limit }
		mut content := strings.new_builder(64)
		info := req.receive_all_data_from_cb_in_builder(mut content, voidptr(&fixture), receive_all_data_fixture_cb)!
		resp := parse_received_response(content.str(), info)!
		body := 'Wikipedia!'
		expected_len := if limit <= 0 || limit > body.len { body.len } else { int(limit) }
		assert resp.body == body[..expected_len]
		assert info.reusable
		assert info.has_truncated_body == (expected_len < body.len)
	}
}

fn test_receive_all_data_chunked_default_download_limit_parses_complete_body() {
	mut fixture := ReceiveAllDataFixture{
		parts: ['HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWiki\r\n', '6\r\npedia!\r\n0\r\n\r\n']
	}
	// download_file_with_progress defaults stop_copying_limit to 65536, so a
	// complete chunked body that fits under it must still parse.
	mut req := Request{ stop_copying_limit: 65536 }
	mut content := strings.new_builder(64)
	info := req.receive_all_data_from_cb_in_builder(mut content, voidptr(&fixture), receive_all_data_fixture_cb)!
	resp := parse_received_response(content.str(), info)!
	assert resp.body == 'Wikipedia!'
	assert !info.has_truncated_body
	assert info.reusable
}

fn check_receive_compressed_body_with_copy_limit(body string, compressed []u8, encoding string, is_chunked bool, limit i64, expected string) ! {
	framing := if is_chunked {
		'Transfer-Encoding: chunked'
	} else {
		'Content-Length: ${compressed.len}'
	}
	headers := 'HTTP/1.1 200 OK\r\n${framing}\r\nContent-Encoding: ${encoding}\r\n\r\n'
	half := compressed.len / 2
	parts := if is_chunked {
		[headers + '${compressed.len:x}\r\n' + compressed[..half].bytestr(),
			compressed[half..].bytestr() + '\r\n0\r\n\r\n']
	} else {
		[headers + compressed[..half].bytestr(), compressed[half..].bytestr()]
	}
	mut fixture := ReceiveAllDataFixture{ parts: parts }
	mut capture := ProgressBodyCapture{}
	mut req := Request{
		stop_copying_limit: limit
		on_progress_body:   receive_all_data_progress_body_cb
		user_ptr:           voidptr(&capture)
	}
	mut content := strings.new_builder(64)
	info := req.receive_all_data_from_cb_in_builder(mut content, voidptr(&fixture), receive_all_data_fixture_cb)!
	resp := parse_received_response(content.str(), info)!
	assert resp.status_code == 200
	assert (resp.header.get(.content_encoding) or { '' }) == encoding
	assert resp.body == expected, 'encoding=${encoding}, chunked=${is_chunked}, limit=${limit}, original=${body.len}'
	assert info.has_truncated_body == (limit > 0 && compressed.len > limit)
	assert capture.data == compressed
	assert capture.reads.last() == u64(compressed.len)
	assert info.reusable
	if limit > 0 {
		assert content.len <= headers.len + limit
		assert resp.body.len <= limit
	}
}

fn test_receive_all_data_copy_limit_preserves_content_encoding() ! {
	for encoding in ['gzip', 'deflate', 'br'] {
		if encoding == 'br' && !brotli.is_available() {
			eprintln('skipping Brotli receive test; libbrotli is not available')
			continue
		}
		for body in ['hello', 'hello'.repeat(200)] {
			compressed := match encoding {
				'gzip' { gzip.compress(body.bytes())! }
				'deflate' { zlib.compress(body.bytes())! }
				else { brotli.compress(body.bytes())! }
			}
			for is_chunked in [true, false] {
				// An ample limit must retain the same content decoding as unlimited reads.
				for limit in [i64(65536), -1, 0] {
					check_receive_compressed_body_with_copy_limit(body, compressed, encoding, is_chunked, limit, body)!
				}
				// The complete encoded body can fit while decompression expands past the limit.
				limit := i64(compressed.len)
				expected := if limit < body.len { body[..int(limit)] } else { body }
				check_receive_compressed_body_with_copy_limit(body, compressed, encoding, is_chunked, limit, expected)!
				// Preserve the existing fallback when a bounded encoded prefix cannot decompress.
				check_receive_compressed_body_with_copy_limit(body, compressed, encoding, is_chunked, 1, compressed[..1].bytestr())!
			}
		}
	}
}

fn test_receive_all_data_stop_receiving_preserves_incomplete_gzip_prefix() ! {
	body := 'gzip prefix should not be partially decoded'.repeat(100)
	compressed := gzip.compress(body.bytes())!
	partial := compressed[..compressed.len - 4]
	headers := 'HTTP/1.1 200 OK\r\nContent-Length: ${compressed.len * 2}\r\nContent-Encoding: gzip\r\n\r\n'
	mut fixture := ReceiveAllDataFixture{
		parts: [headers + partial.bytestr()]
	}
	mut req := Request{
		stop_receiving_limit: i64(headers.len + partial.len - 1)
	}
	mut content := strings.new_builder(64)
	info := req.receive_all_data_from_cb_in_builder(mut content, voidptr(&fixture),
		receive_all_data_fixture_cb)!
	assert info.has_truncated_body
	assert !info.reusable
	resp := parse_received_response(content.str(), info)!
	assert resp.body.bytes() == partial
}

fn test_download_preview_stays_bounded_for_large_brotli_body() ! {
	if !brotli.is_available() {
		eprintln('skipping large Brotli preview test; libbrotli is not available')
		return
	}
	// A pre-encoded 32 MiB zero body keeps the test focused on decoding the preview.
	compressed := $embed_file('testdata/response_preview_32m_zeros.br').to_string()
	assert compressed.len < 65536
	wire := 'HTTP/1.1 200 OK\r\nContent-Encoding: br\r\nContent-Length: ${compressed.len}\r\n\r\n${compressed}'
	resp := parse_received_response(wire, ReceivedResponseInfo{
		stop_copying_limit: 65536
	})!
	assert resp.body.len == 65536
	assert resp.body.bytes() == []u8{len: 65536}
}

struct RequestBodyLimitTestReader {
	text string
mut:
	position int
}

fn (mut source RequestBodyLimitTestReader) read(mut buffer []u8) !int {
	if source.position >= source.text.len {
		return io.Eof{}
	}
	n := copy(mut buffer, source.text[source.position..].bytes())
	source.position += n
	return n
}

fn parse_request_with_test_limit(raw string, limit int) !Request {
	mut reader := io.new_buffered_reader(
		reader: &RequestBodyLimitTestReader{
			text: raw
		}
	)
	return parse_request_with_body_limit(mut reader, limit)
}

fn test_request_body_limit_accepts_exact_boundary_and_zero_means_unlimited() {
	request := parse_request_with_test_limit('POST / HTTP/1.1\r\nContent-Length: 3\r\n\r\nabc', 3)!
	assert request.data == 'abc'
	unlimited := parse_request_with_test_limit('POST / HTTP/1.1\r\nContent-Length: 4\r\n\r\nbody', 0)!
	assert unlimited.data == 'body'
}

fn test_request_body_limit_rejects_before_reading_body() {
	if _ := parse_request_with_test_limit('POST / HTTP/1.1\r\nContent-Length: 4\r\n\r\n', 3) {
		assert false, 'accepted Content-Length above the configured limit'
	} else {
		assert err is RequestBodyLimitError
	}
}

fn test_public_parse_request_has_a_safe_default_limit() {
	mut reader := io.new_buffered_reader(
		reader: &RequestBodyLimitTestReader{
			text: 'POST / HTTP/1.1\r\nContent-Length: ${default_max_http1_request_body_size + 1}\r\n\r\n'
		}
	)
	if _ := parse_request(mut reader) {
		assert false, 'public parse_request accepted a body above its default limit'
	} else {
		assert err is RequestBodyLimitError
	}
}

fn test_request_head_str_enforces_total_size_limit() {
	prefix := 'GET / HTTP/1.1\r\nX: '
	suffix := '\r\n\r\n'
	value_len := default_max_http1_request_head_size - prefix.len - suffix.len
	within_limit := prefix + 'a'.repeat(value_len) + suffix
	assert within_limit.len == default_max_http1_request_head_size
	parse_request_head_str(within_limit) or { panic('accepted boundary request head: ${err}') }

	over_limit := prefix + 'a'.repeat(value_len + 1) + suffix
	if _ := parse_request_head_str(over_limit) {
		assert false, 'accepted request head above the configured size limit'
	} else {
		assert err is RequestHeaderLimitError
	}
}

fn test_request_body_limit_rejects_invalid_content_lengths() {
	invalid_values := ['', '-1', '+1', '1x', '${max_int}0']
	for value in invalid_values {
		if _ := parse_request_with_test_limit('POST / HTTP/1.1\r\nContent-Length: ${value}\r\n\r\n', 3) {
			assert false, 'accepted invalid Content-Length `${value}`'
		} else {
			assert err is RequestFramingError
		}
	}
	with_ows := parse_request_with_test_limit('POST / HTTP/1.1\r\nContent-Length: 3 \t\r\n\r\nabc', 3)!
	assert with_ows.data == 'abc'
}

fn test_request_body_limit_checks_duplicate_content_lengths() {
	identical := parse_request_with_test_limit('POST / HTTP/1.1\r\nContent-Length: 3\r\nContent-Length: 03\r\n\r\nabc', 3)!
	assert identical.data == 'abc'
	if _ := parse_request_with_test_limit('POST / HTTP/1.1\r\nContent-Length: 3\r\nContent-Length: 4\r\n\r\n', 4) {
		assert false, 'accepted conflicting Content-Length values'
	} else {
		assert err is RequestFramingError
	}
}

fn test_request_body_limit_rejects_unsupported_transfer_encoding() {
	for headers in ['Transfer-Encoding: chunked', 'Transfer-Encoding: gzip',
		'Content-Length: 1\r\nTransfer-Encoding: chunked'] {
		if _ := parse_request_with_test_limit('POST / HTTP/1.1\r\n${headers}\r\n\r\n', 3) {
			assert false, 'accepted unsupported request framing: ${headers}'
		} else {
			assert err is RequestFramingError
		}
	}
}

fn test_request_body_limit_rejects_negative_limit() {
	if _ := parse_request_with_test_limit('GET / HTTP/1.1\r\n\r\n', -1) {
		assert false, 'accepted a negative request body limit'
	}
}
