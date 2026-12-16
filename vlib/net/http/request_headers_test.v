module http

import strings

// The spaces and tabs at the start and end of a field value are optional
// whitespace (OWS), not part of the value (RFC 9110 section 5.5). Like Go's
// `Header.Write`, `Header.render` does not write them, while the stored value
// keeps them. See https://github.com/vlang/v/issues/30617 .

fn test_render_trims_spaces_around_a_value_and_storage_keeps_them() {
	mut h := new_header()
	h.add_custom('X-Pad', '  padded  ')!
	assert h.render() == 'X-Pad: padded\r\n'
	assert h.get_custom('X-Pad')? == '  padded  '
	assert h.custom_values('X-Pad') == ['  padded  ']
	assert h.str() == 'X-Pad: padded\r\n'
}

fn test_render_trims_tabs_and_keeps_whitespace_inside_a_value() {
	for value, wire in {
		'\tvalue\t':            'value'
		' \t a  b\tc \t ':      'a  b\tc'
		'text/html':            'text/html'
		'col1\tcol2':           'col1\tcol2'
		'\x0bvt and ff\x0c':    '\x0bvt and ff\x0c'
		' \x01 control bytes ': '\x01 control bytes'
		'h\xc3\xa9llo \xff ':   'h\xc3\xa9llo \xff'
	} {
		mut h := new_header()
		h.add_custom('X-Foo', value)!
		assert h.render() == 'X-Foo: ${wire}\r\n', value.bytes().str()
		assert h.custom_values('X-Foo') == [value]
	}
}

fn test_a_value_of_only_whitespace_renders_like_an_empty_value() {
	mut empty := new_header()
	empty.add_custom('X-Foo', '')!
	assert empty.render() == 'X-Foo: \r\n'
	for value in [' ', '\t', '   ', ' \t \t '] {
		mut h := new_header()
		h.add_custom('X-Foo', value)!
		assert h.render() == empty.render()
		assert h.custom_values('X-Foo') == [value]
	}
}

fn test_every_writer_renders_the_trimmed_value() {
	value := ' \tv  1\t '
	mut h := new_header()
	h.add(.location, value)
	h.set(.etag, value)
	h.add_map({
		CommonHeader.vary: value
	})
	h.add_custom('X-Foo', value)!
	h.set_custom('X-Bar', value)!
	h.add_custom_map({
		'X-Baz': value
	})!
	assert h.render() == 'Location: v  1\r\nETag: v  1\r\nVary: v  1\r\nX-Foo: v  1\r\nX-Bar: v  1\r\nX-Baz: v  1\r\n'
	for k in h.keys() {
		assert h.custom_values(k) == [value]
	}
	assert new_header().join(h).render() == h.render()
	assert new_header(key: .location, value: value).render() == 'Location: v  1\r\n'
	assert new_header_from_map({
		CommonHeader.location: value
	}).render() == 'Location: v  1\r\n'
	assert new_custom_header_from_map({
		'X-Foo': value
	})!.render() == 'X-Foo: v  1\r\n'
	// the other render flags write the same value
	assert h.render(canonicalize: true) == h.render()
	assert h.render(version: .v2_0) == h.render().to_lower()
	mut sb := strings.new_builder(64)
	h.render_into_sb(mut sb)
	assert sb.str() == h.render()
}

fn test_a_value_with_cr_lf_replaced_is_trimmed_after_the_replacement() {
	// add stores a space for each CR and LF, which Go also does before it
	// trims the value.
	mut h := new_header()
	h.add(.location, '\r\n/next\r\n')
	assert h.values(.location) == ['  /next  ']
	assert h.render() == 'Location: /next\r\n'
}

fn test_the_response_writers_send_the_trimmed_value() {
	mut resp := new_response(
		status: .ok
		header: new_header(key: .content_type, value: ' text/plain ')
		body:   'ok'
	)
	resp.header.add_custom('X-Pad', '  padded  ')!
	resp.header.add_custom('X-Empty', ' \t ')!
	expected := 'HTTP/1.1 200 OK\r\n' + 'Content-Type: text/plain\r\n' + 'Content-Length: 2\r\n' +
		'X-Pad: padded\r\n' + 'X-Empty: \r\n' + '\r\n' + 'ok'
	assert resp.bytestr() == expected
	assert resp.bytes().bytestr() == expected
	mut sb := strings.new_builder(128)
	resp.write_to(mut sb)
	assert sb.bytestr() == expected
	// what a client reads back is the value without the whitespace
	parsed := parse_response(expected)!
	assert parsed.header.custom_values('X-Pad') == ['padded']
	assert parsed.header.get(.content_type)? == 'text/plain'
}

fn test_the_request_writer_also_sends_the_trimmed_value() {
	mut req := Request{}
	req.header.add_custom('X-Pad', '  padded  ')!
	raw := req.build_request_headers(.get, 'example.com', 80, '/')!
	assert raw.contains('\r\nX-Pad: padded\r\n'), raw
	assert req.header.custom_values('X-Pad') == ['  padded  ']
}

// `render(canonicalize: true)` spells a field name by one of two rules:
// - a name that has a `CommonHeader` is spelled like `CommonHeader.str()`, which
//   for the names in the IANA HTTP Field Name Registry is the registered spelling;
// - any other name gets the first letter and each letter after a `-` in upper
//   case and the rest in lower case, like Go's `textproto.CanonicalMIMEHeaderKey`.
// See https://github.com/vlang/v/issues/29969.

// common_headers_not_mechanical lists every `CommonHeader` whose spelling is not
// the one of the second rule. Go, which has that rule only, spells them
// `Accept-Ch`, `Dnt`, `Etag`, `Sec-Websocket-Key`, `Www-Authenticate`, ...
const common_headers_not_mechanical = ['Accept-CH', 'Accept-CH-Lifetime', 'DNT', 'ETag', 'Expect-CT',
	'NEL', 'Sec-WebSocket-Accept', 'Sec-WebSocket-Key', 'SourceMap', 'TE', 'WWW-Authenticate',
	'X-DNS-Prefetch-Control', 'X-XSS-Protection']

// canonical_name returns the field name that `render(canonicalize: true)` writes
// for a field that was added as `name`.
fn canonical_name(name string) string {
	mut h := new_header()
	h.add_custom(name, 'v') or { panic(err) }
	return h.render(canonicalize: true).all_before(':')
}

// common_headers returns every `CommonHeader`.
fn common_headers() []CommonHeader {
	mut res := []CommonHeader{}
	for i := 0; true; i++ {
		header := CommonHeader.from(i) or { break }
		res << header
	}
	return res
}

// mechanical_name spells `name` by the rule of Go's `textproto.CanonicalMIMEHeaderKey`.
fn mechanical_name(name string) string {
	mut res := name.bytes()
	mut upper := true
	for i, c in res {
		if upper && c >= `a` && c <= `z` {
			res[i] = c - 32
		} else if !upper && c >= `A` && c <= `Z` {
			res[i] = c + 32
		}
		upper = c == `-`
	}
	return res.bytestr()
}

fn test_canonicalize_keeps_the_common_header_spelling_of_the_issue_names() {
	for name in ['www-authenticate', 'Www-Authenticate', 'WWW-Authenticate', 'WWW-AUTHENTICATE'] {
		assert canonical_name(name) == 'WWW-Authenticate'
	}
	for name in ['etag', 'Etag', 'ETag', 'ETAG'] {
		assert canonical_name(name) == 'ETag'
	}
	for name in ['te', 'Te', 'tE', 'TE'] {
		assert canonical_name(name) == 'TE'
	}
	for name in ['expect-ct', 'Expect-Ct', 'Expect-CT', 'EXPECT-CT'] {
		assert canonical_name(name) == 'Expect-CT'
	}
	for name in ['dnt', 'Dnt', 'DNT'] {
		assert canonical_name(name) == 'DNT'
	}
}

fn test_canonicalize_agrees_with_common_header_str() {
	headers := common_headers()
	assert headers.len > 100
	for header in headers {
		name := header.str()
		assert canonical_name(name) == name
		assert canonical_name(name.to_lower()) == name
		assert canonical_name(name.to_upper()) == name
		mut h := new_header()
		h.add(header, 'v')
		assert h.render(canonicalize: true) == '${name}: v\r\n'
	}
}

fn test_canonicalize_common_headers_that_differ_from_the_mechanical_rule() {
	names := common_headers().map(it.str())
	assert names.filter(mechanical_name(it) != it) == common_headers_not_mechanical
	for name in common_headers_not_mechanical {
		assert canonical_name(name.to_lower()) == name
		assert canonical_name(mechanical_name(name)) == name
	}
}

fn test_canonicalize_other_names_follow_the_mechanical_rule() {
	assert canonical_name('x-custom-header') == 'X-Custom-Header'
	assert canonical_name('x-CUSTOM-header') == 'X-Custom-Header'
	assert canonical_name('X-REQUEST-ID') == 'X-Request-Id'
	// a registered name that has no `CommonHeader` is not special
	assert canonical_name('Content-MD5') == 'Content-Md5'
	assert canonical_name('HTTP2-Settings') == 'Http2-Settings'
	assert canonical_name('P3P') == 'P3p'
	assert canonical_name('Sec-WebSocket-Version') == 'Sec-Websocket-Version'
	// single letters
	assert canonical_name('a') == 'A'
	assert canonical_name('Z') == 'Z'
	assert canonical_name('a-b') == 'A-B'
	// digits
	assert canonical_name('x-1st-header') == 'X-1st-Header'
	assert canonical_name('1abc') == '1abc'
	assert canonical_name('x9Y') == 'X9y'
	// leading, trailing and double hyphens
	assert canonical_name('-foo') == '-Foo'
	assert canonical_name('foo-') == 'Foo-'
	assert canonical_name('foo--bar') == 'Foo--Bar'
	assert canonical_name('-') == '-'
	// only a `-` starts a new word, and it is not the same as a `_`
	assert canonical_name('x_custom_header') == 'X_custom_header'
	assert canonical_name('x.y') == 'X.y'
	assert canonical_name('sec_websocket_key') == 'Sec_websocket_key'
}

fn test_canonicalize_other_names_match_the_mechanical_rule_exhaustively() {
	// every name of 1 to 5 characters over: a letter in each case, a digit,
	// the hyphen and another character that is valid in a field name
	alphabet := ['a', 'Z', '1', '-', '_']
	mut names := ['']
	mut checked := 0
	for _ in 0 .. 5 {
		mut longer := []string{cap: names.len * alphabet.len}
		for prefix in names {
			for c in alphabet {
				longer << prefix + c
			}
		}
		for name in longer {
			assert canonical_name(name) == mechanical_name(name), name
			checked++
		}
		names = longer.clone()
	}
	assert checked == 5 + 25 + 125 + 625 + 3125
}

fn test_canonicalize_changes_the_rendered_name_only() {
	mut h := new_header()
	h.add_custom('etag', 'a')!
	h.add_custom('x-CUSTOM-header', 'b')!
	assert h.render() == 'etag: a\r\nx-CUSTOM-header: b\r\n'
	assert h.render(canonicalize: true) == 'ETag: a\r\nX-Custom-Header: b\r\n'
	// HTTP/2 field names are lower case, with or without `canonicalize`
	assert h.render(version: .v2_0, canonicalize: true) == 'etag: a\r\nx-custom-header: b\r\n'
	// the header keeps the spelling it was given
	assert h.keys() == ['etag', 'x-CUSTOM-header']
}

fn test_build_request_headers_with_empty_body_adds_content_length_zero() {
	// Create a request with no data.
	mut req := Request{}
	// Build the headers for it. Ensure that Content-Length: 0 is added
	// for requests without a body, which is required by some servers.
	// We use a POST request, as it is most likely to be affected by this.
	headers := req.build_request_headers(.post, 'localhost', 80, '/')!
	assert headers.contains('Content-Length: 0\r\n')
}

fn test_build_request_headers_comma_combines_repeated_fields() {
	mut req := Request{}
	req.header.add_custom('Accept', 'text/html')!
	req.header.add_custom('Accept', 'application/json')!
	headers := req.build_request_headers(.get, 'localhost', 80, '/')!
	assert headers.contains('Accept: text/html, application/json\r\n')
}

fn test_build_request_headers_trims_repeated_fields_before_combining() {
	mut req := Request{}
	req.header.add_custom('X-Foo', ' a ')!
	req.header.add_custom('X-Foo', ' b ')!
	headers := req.build_request_headers(.get, 'localhost', 80, '/')!
	assert headers.contains('X-Foo: a, b\r\n')
}

fn test_build_request_headers_preserves_trailing_empty_repeated_field() {
	mut req := Request{}
	req.header.add_custom('X-Foo', 'a')!
	req.header.add_custom('X-Foo', '')!
	headers := req.build_request_headers(.get, 'localhost', 80, '/')!
	assert headers.count('X-Foo:') == 2
	parsed := parse_request_str(headers)!
	assert parsed.header.custom_values('X-Foo') == ['a', '']
}

fn test_build_request_headers_does_not_add_content_length_to_trace() {
	req := Request{}
	headers := req.build_request_headers(.trace, 'localhost', 80, '/')!
	assert !headers.contains('Content-Length:')
}

fn test_build_request_headers_rejects_trace_body() {
	req := Request{
		method: .trace
		data:   'body'
	}
	if _ := req.build_request_headers(.trace, 'localhost', 80, '/') {
		assert false, 'TRACE request bodies must not be serialized without framing'
	}
}

fn test_build_request_headers_semicolon_combines_case_insensitive_cookie_fields() {
	mut req := Request{}
	req.header.add_custom('cookie', 'a=1')!
	req.header.add_custom('cookie', 'b=2')!
	headers := req.build_request_headers(.get, 'localhost', 80, '/')!
	assert headers.count('Cookie:') == 1
	assert headers.contains('Cookie: a=1; b=2\r\n')
}

fn test_build_request_headers_preserves_present_empty_cookie_field() {
	mut req := Request{}
	req.header.add_custom('Cookie', '')!
	headers := req.build_request_headers(.get, 'localhost', 80, '/')!
	assert headers.contains('Cookie: \r\n')
}

fn test_build_request_headers_deduplicates_header_name_casing() {
	mut req := Request{}
	req.header.add_custom('X-Foo', 'a')!
	req.header.add_custom('x-foo', 'b')!
	headers := req.build_request_headers(.get, 'localhost', 80, '/')!
	assert headers.count('X-Foo:') == 1
	assert headers.contains('X-Foo: a, b\r\n')
}

fn test_build_request_headers_preserves_nondefault_port_for_scheme() {
	req := Request{}
	http_headers := req.build_request_headers_with(.get, 'example.com', 443, 80, '/', '',
		new_header())!
	assert http_headers.contains('Host: example.com:443\r\n')
	https_headers := req.build_request_headers_with(.get, 'example.com', 80, 443, '/', '',
		new_header())!
	assert https_headers.contains('Host: example.com:80\r\n')
}

fn test_build_request_headers_brackets_ipv6_authority() {
	req := Request{}
	headers := req.build_request_headers_with(.get, '2001:db8::1', 443, 443, '/', '', new_header())!
	assert headers.contains('Host: [2001:db8::1]\r\n')
}

// The cookies of a request (`Request.add_cookie`, the `cookies` map that `http.fetch`
// fills) are written into one `Cookie` header as `name=value` pairs. These tests check
// that no name and no value can add a header line, split the header or add a pair.
//
// Two things are deliberately not pinned, because they belong to other helpers:
// whether a value with a space or comma inside it is quoted (`sanitize_cookie_value`),
// and which of the separators other than `;` and `=` a name may contain
// (`is_cookie_name_valid`). Such cases are compared after reading the header back.

const plain_request_lines = ['GET / HTTP/1.1', 'Host: example.com', 'User-Agent: v.http',
	'Content-Length: 0', 'Connection: close']

// h1_request returns the bytes of the HTTP/1.1 request that `req` sends.
fn h1_request(req Request) string {
	return req.build_request_headers(.get, 'example.com', 80, '/') or { panic(err) }
}

// h1_expected returns the request that h1_request produces for a request that has
// nothing but the given Cookie header line (an empty string for no line at all).
fn h1_expected(cookie_line string) string {
	return 'GET / HTTP/1.1\r\nHost: example.com\r\nUser-Agent: v.http\r\nContent-Length: 0\r\n${cookie_line}Connection: close\r\n\r\n'
}

// sent_cookies checks that the request `req` sends has the lines of a request
// without cookies plus at most one Cookie line, and returns the cookies that the
// server side of this module reads from it, as `name=value` strings.
fn sent_cookies(req Request) []string {
	raw := h1_request(req)
	assert raw.ends_with('\r\n\r\n'), raw.bytes().str()
	lines := raw.all_before('\r\n\r\n').split('\r\n')
	for line in lines {
		assert !line.contains_any('\r\n'), raw.bytes().str()
	}
	assert lines.filter(!it.starts_with('Cookie: ')) == plain_request_lines, raw.bytes().str()
	assert lines.len <= plain_request_lines.len + 1, raw.bytes().str()
	parsed := parse_request_head_str(raw) or { panic(err) }
	return read_cookies(parsed.header, '').map('${it.name}=${it.value}')
}

fn request_with_cookie(name string, value string) Request {
	mut req := Request{}
	req.add_cookie(Cookie{ name: name, value: value })
	return req
}

fn test_ordinary_request_cookies_are_written_unchanged() {
	for value in ['abc123', '', 'dGVzdA==', 'a+b/c=d', 'eyJhbGciOiJIUzI1NiJ9.e30.x-y_z', 'a%20b%3B',
		'1|2|3', "it's", '[1:2]{3}<4>(5)?@*!#$&^`~'] {
		req := request_with_cookie('sid', value)
		assert req.cookie_header_value() == 'sid=${value}'
		assert h1_request(req) == h1_expected('Cookie: sid=${value}\r\n')
		assert sent_cookies(req) == ['sid=${value}']
	}
	assert h1_request(Request{}) == h1_expected('')
}

fn test_request_cookies_keep_their_order_and_come_before_cookie_header_values() {
	mut req := Request{}
	req.add_cookie(Cookie{ name: 'zeta', value: '1' })
	req.add_cookie(Cookie{ name: 'alpha', value: '2' })
	req.add_cookie(Cookie{ name: 'mid', value: '3' })
	assert req.cookie_header_value() == 'zeta=1; alpha=2; mid=3'
	// Explicit Cookie header values are appended as they are.
	req.header.add(.cookie, 'theme=dark; lang=en')
	req.header.add_custom('cookie', 'k="q"')!
	assert req.cookie_header_value() == 'zeta=1; alpha=2; mid=3; theme=dark; lang=en; k="q"'
	assert h1_request(req) == h1_expected('Cookie: zeta=1; alpha=2; mid=3; theme=dark; lang=en; k="q"\r\n')
	assert sent_cookies(req) == ['zeta=1', 'alpha=2', 'mid=3', 'theme=dark', 'lang=en', 'k=q']
}

fn test_request_cookie_name_with_crlf_adds_no_header_line() {
	for name in ['x\r\nInjected: 1', 'x\r\nInjected:1', 'x\nInjected:1', 'x\rInjected:1', '\r\n',
		'x\r\n\r\nbody'] {
		req := request_with_cookie(name, 'v')
		assert req.cookie_header_value() == '', name.bytes().str()
		assert h1_request(req) == h1_expected(''), name.bytes().str()
		assert sent_cookies(req) == []
		// The other cookies of the request are still sent.
		mut several := Request{}
		several.add_cookie(Cookie{ name: 'first', value: '1' })
		several.add_cookie(Cookie{ name: name, value: 'v' })
		several.add_cookie(Cookie{ name: 'last', value: '2' })
		assert h1_request(several) == h1_expected('Cookie: first=1; last=2\r\n'), name.bytes().str()
	}
}

fn test_request_cookie_value_with_crlf_adds_no_header_line() {
	req := request_with_cookie('c', 'x\r\nInjected:1')
	assert req.cookie_header_value() == 'c=xInjected:1'
	assert h1_request(req) == h1_expected('Cookie: c=xInjected:1\r\n')
	for value, want in {
		'x\r\nInjected: 1': 'xInjected: 1'
		'x\nInjected: 1':   'xInjected: 1'
		'x\rInjected: 1':   'xInjected: 1'
		'x\r\n\r\nbody':    'xbody'
	} {
		assert sent_cookies(request_with_cookie('c', value)) == ['c=${want}'], value.bytes().str()
	}
}

fn test_request_cookie_value_cannot_add_a_cookie() {
	req := request_with_cookie('c', 'a;admin=1')
	assert req.cookie_header_value() == 'c=aadmin=1'
	assert h1_request(req) == h1_expected('Cookie: c=aadmin=1\r\n')
	assert sent_cookies(req) == ['c=aadmin=1']
	assert sent_cookies(request_with_cookie('c', 'a; admin=1')) == ['c=a admin=1']
	assert sent_cookies(request_with_cookie('c', ';')) == ['c=']
	// A quote cannot close a quoted value early either.
	assert sent_cookies(request_with_cookie('c', ' a"; admin=1')) == ['c= a admin=1']
}

fn test_request_cookie_value_drops_the_bytes_a_cookie_value_cannot_hold() {
	for value, want in {
		'a"b':          'ab'
		'"abc"':        'abc'
		'a\\b':         'ab'
		'caf\xc3\xa9':  'caf'
		'\xff\xfe':     ''
		'a\x00b':       'ab'
		'a\tb':         'ab'
		'a\x7fb':       'ab'
		'\x01\x1f\x7f': ''
	} {
		req := request_with_cookie('c', value)
		assert req.cookie_header_value() == 'c=${want}', value.bytes().str()
		assert h1_request(req) == h1_expected('Cookie: c=${want}\r\n'), value.bytes().str()
		assert sent_cookies(req) == ['c=${want}'], value.bytes().str()
	}
}

fn test_request_cookie_value_keeps_spaces_and_commas() {
	// A space or comma at either end needs quotes to survive; the reader strips them.
	for value in [' a', 'a ', ',a', 'a,', ' ', ','] {
		req := request_with_cookie('c', value)
		assert req.cookie_header_value() == 'c="${value}"'
		assert sent_cookies(req) == ['c=${value}']
	}
	for value in ['a b', 'a,b', 'Mon, 02 Jan 2006', 'a, b c'] {
		req := request_with_cookie('c', value)
		assert req.cookie_header_value() in ['c=${value}', 'c="${value}"']
		assert sent_cookies(req) == ['c=${value}']
	}
}

fn test_request_cookie_with_an_unusable_name_is_left_out() {
	for name in ['', ' ', 'a b', ' a', 'a ', 'a;b', 'a; admin', ';', 'a=b', 'a=1; admin', '=',
		'a\tb', 'a\x00b', '\x1f', 'a\x7f', 'na\xc3\xafve', '\xff'] {
		req := request_with_cookie(name, '1')
		assert req.cookie_header_value() == '', name.bytes().str()
		assert h1_request(req) == h1_expected(''), name.bytes().str()
		mut several := Request{}
		several.add_cookie(Cookie{ name: 'first', value: '1' })
		several.add_cookie(Cookie{ name: name, value: '1' })
		several.add_cookie(Cookie{ name: 'last', value: '2' })
		assert several.cookie_header_value() == 'first=1; last=2', name.bytes().str()
		assert sent_cookies(several) == ['first=1', 'last=2'], name.bytes().str()
	}
}

fn test_request_cookie_token_name_is_written_unchanged() {
	for name in ['sid', 'SID', '__Host-id', '__Secure-id', 'a.b', 'a-b_c', '0', "!#$%&'*+-.^_`|~",
		'azAZ09'] {
		req := request_with_cookie(name, 'v')
		assert req.cookie_header_value() == '${name}=v'
		assert h1_request(req) == h1_expected('Cookie: ${name}=v\r\n')
		assert sent_cookies(req) == ['${name}=v']
	}
}

fn test_request_cookie_name_and_value_with_any_byte() {
	for i in 0 .. 256 {
		b := u8(i)
		// As part of a name: the pair is left out, or it is read back as that one pair.
		name := [u8(`a`), b, `b`].bytestr()
		by_name := request_with_cookie(name, 'v')
		got_name := by_name.cookie_header_value()
		assert got_name in ['', '${name}=v'], 'name byte ${i}: ${got_name.bytes()}'
		if b <= 0x20 || b >= 0x7f || b in [`;`, `=`] {
			assert got_name == '', 'name byte ${i}: ${got_name.bytes()}'
		}
		if b.is_alnum() || b in [`-`, `_`, `.`] {
			assert got_name == '${name}=v', 'name byte ${i}'
		}
		want_name := if got_name == '' { []string{} } else { [got_name] }
		assert sent_cookies(by_name) == want_name, 'name byte ${i}'

		// As part of a value: the byte is dropped or kept, and one pair is read back.
		value := [u8(`x`), b, `y`].bytestr()
		by_value := request_with_cookie('c', value)
		got_value := by_value.cookie_header_value()
		assert got_value in ['c=xy', 'c=${value}', 'c="${value}"'], 'value byte ${i}: ${got_value.bytes()}'
		if b < 0x20 || b >= 0x7f || b in [`;`, `"`, `\\`] {
			assert got_value == 'c=xy', 'value byte ${i}: ${got_value.bytes()}'
		}
		if b.is_alnum() || b in [`=`, `-`, `_`, `.`, `/`, `+`, `%`] {
			assert got_value == 'c=${value}', 'value byte ${i}'
		}
		want_value := if got_value == 'c=xy' { 'c=xy' } else { 'c=${value}' }
		assert sent_cookies(by_value) == [want_value], 'value byte ${i}'
	}
}

fn test_request_cookies_map_is_sanitized() {
	req := Request{
		cookies: {
			'sid':              'abc'
			'x\r\nInjected: 1': 'v'
			'c':                'x\r\nInjected:1'
			'a; admin':         '1'
			'd':                'a;admin=1'
		}
	}
	assert req.cookie_header_value() == 'sid=abc; c=xInjected:1; d=aadmin=1'
	assert h1_request(req) == h1_expected('Cookie: sid=abc; c=xInjected:1; d=aadmin=1\r\n')
	assert sent_cookies(req) == ['sid=abc', 'c=xInjected:1', 'd=aadmin=1']

	mut filled := Request{}
	filled.cookies['x\r\nInjected: 1'] = 'v'
	filled.cookies['c'] = 'v\r\nInjected:1'
	assert h1_request(filled) == h1_expected('Cookie: c=vInjected:1\r\n')
}

fn test_fetch_config_cookies_are_sanitized() {
	// `http.fetch` sends the request that `http.prepare` returns.
	req := prepare(
		url:     'http://example.com/'
		cookies: {
			'sid':              'abc'
			'x\r\nInjected: 1': 'v'
			'c':                'x\r\nInjected:1'
			'a=1; admin':       '1'
			'd':                'a;admin=1'
		}
	)!
	assert req.cookie_header_value() == 'sid=abc; c=xInjected:1; d=aadmin=1'
	assert h1_request(req) == h1_expected('Cookie: sid=abc; c=xInjected:1; d=aadmin=1\r\n')
	assert sent_cookies(req) == ['sid=abc', 'c=xInjected:1', 'd=aadmin=1']
}

fn test_pooled_request_without_connection_close_is_sanitized() {
	req := Request{
		cookies: {
			'x\r\nInjected: 1': 'v'
			'c':                'x\r\nInjected:1'
		}
	}
	raw := req.build_request_headers_opts(.get, 'example.com', 80, 80, '/', '', req.header, false)!
	assert raw == 'GET / HTTP/1.1\r\nHost: example.com\r\nUser-Agent: v.http\r\nContent-Length: 0\r\nCookie: c=xInjected:1\r\n\r\n'
}

fn test_request_cookie_returns_the_cookie_as_it_was_added() {
	mut req := Request{}
	req.add_cookie(Cookie{ name: 'c', value: 'a;b"c\r\n' })
	req.add_cookie(Cookie{ name: 'a b', value: 'v' })
	stored := req.cookie('c') or { panic('cookie `c` is missing') }
	assert stored.value == 'a;b"c\r\n'
	unusable := req.cookie('a b') or { panic('cookie `a b` is missing') }
	assert unusable.value == 'v'
	assert req.cookie_header_value() == 'c=abc'
}

fn test_to_h2_request_sanitizes_request_cookies() {
	req := Request{
		cookies: {
			'sid':              'abc'
			'x\r\nInjected: 1': 'v'
			'c':                'x\r\nInjected:1'
			'a; admin':         '1'
			'd':                'a;admin=1'
		}
	}
	mut header := new_header()
	header.add(.cookie, 'theme=dark')
	h2req := req.to_h2_request(.get, 'example.com', '/', '', header)
	cookie := h2req.headers.filter(it.name == 'cookie')
	assert cookie.len == 1
	assert cookie[0].value == 'sid=abc; c=xInjected:1; d=aadmin=1; theme=dark'
	for field in h2req.headers {
		assert !field.name.contains_any('\r\n'), field.name.bytes().str()
		assert !field.value.contains_any('\r\n'), field.value.bytes().str()
	}

	// A request whose cookies are all left out has no cookie field at all.
	unusable := Request{
		cookies: {
			'x\r\nInjected: 1': 'v'
		}
	}
	h2none := unusable.to_h2_request(.get, 'example.com', '/', '', new_header())
	assert !h2none.headers.any(it.name == 'cookie')
}
