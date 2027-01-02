module http

import strings
import time
import net
import compress.zlib
import compress.gzip
import compress.brotli
import io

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

const test_whitespace_values = [' ', '\t', '   ', ' \t \t ']!

fn test_a_value_of_only_whitespace_renders_like_an_empty_value() {
	mut empty := new_header()
	empty.add_custom('X-Foo', '')!
	assert empty.render() == 'X-Foo: \r\n'
	for value in test_whitespace_values {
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

const test_www_authenticate_spellings = ['www-authenticate', 'Www-Authenticate', 'WWW-Authenticate',
	'WWW-AUTHENTICATE']!
const test_etag_spellings = ['etag', 'Etag', 'ETag', 'ETAG']!
const test_te_spellings = ['te', 'Te', 'tE', 'TE']!
const test_expect_ct_spellings = ['expect-ct', 'Expect-Ct', 'Expect-CT', 'EXPECT-CT']!
const test_dnt_spellings = ['dnt', 'Dnt', 'DNT']!

fn test_canonicalize_keeps_the_common_header_spelling_of_the_issue_names() {
	for name in test_www_authenticate_spellings {
		assert canonical_name(name) == 'WWW-Authenticate'
	}
	for name in test_etag_spellings {
		assert canonical_name(name) == 'ETag'
	}
	for name in test_te_spellings {
		assert canonical_name(name) == 'TE'
	}
	for name in test_expect_ct_spellings {
		assert canonical_name(name) == 'Expect-CT'
	}
	for name in test_dnt_spellings {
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

const test_ordinary_cookie_values = ['abc123', '', 'dGVzdA==', 'a+b/c=d',
	'eyJhbGciOiJIUzI1NiJ9.e30.x-y_z', 'a%20b%3B', '1|2|3', "it's", '[1:2]{3}<4>(5)?@*!#$&^`~']!

fn test_ordinary_request_cookies_are_written_unchanged() {
	for value in test_ordinary_cookie_values {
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

const test_cookie_values_requiring_quotes = [' a', 'a ', ',a', 'a,', ' ', ',']!
const test_cookie_values_with_inner_separators = ['a b', 'a,b', 'Mon, 02 Jan 2006', 'a, b c']!

fn test_request_cookie_value_keeps_spaces_and_commas() {
	// A space or comma at either end needs quotes to survive; the reader strips them.
	for value in test_cookie_values_requiring_quotes {
		req := request_with_cookie('c', value)
		assert req.cookie_header_value() == 'c="${value}"'
		assert sent_cookies(req) == ['c=${value}']
	}
	for value in test_cookie_values_with_inner_separators {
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

const test_cookie_token_names = ['sid', 'SID', '__Host-id', '__Secure-id', 'a.b', 'a-b_c', '0',
	"!#$%&'*+-.^_`|~", 'azAZ09']!

fn test_request_cookie_token_name_is_written_unchanged() {
	for name in test_cookie_token_names {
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

fn test_cookie_jar_empty() {
	j := new_cookie_jar()
	assert j.cookies('https://example.com/') == []
	assert j.cookies_header('https://example.com/') == ''
}

fn test_cookie_jar_store_and_retrieve() {
	mut j := new_cookie_jar()
	j.set_cookies('https://example.com/path', [
		Cookie{ name: 'a', value: '1' },
		Cookie{ name: 'b', value: '2', path: '/path' },
	])
	cs := j.cookies('https://example.com/path')
	assert cs.len == 2
	assert j.cookies_header('https://example.com/path') == 'b=2; a=1'
}

// A server that gets two cookies with the same name often takes the first one, so the
// cookie of the more specific path has to come first (RFC 6265, section 5.4).
fn test_cookie_jar_sends_longer_paths_first() {
	mut j := new_cookie_jar()
	j.set_cookies('https://example.com/', cookie_jar_response_cookies([
		'theme=light; Path=/',
		'theme=dark; Path=/admin',
		'lang=en; Path=/',
		'theme=blue; Path=/admin/users',
	]))
	assert j.cookies_header('https://example.com/') == 'theme=light; lang=en'
	assert j.cookies_header('https://example.com/admin') == 'theme=dark; theme=light; lang=en'
	assert j.cookies_header('https://example.com/admin/users') == 'theme=blue; theme=dark; theme=light; lang=en'
}

// A new value does not change the creation time that decides the order (RFC 6265, section 5.3).
fn test_cookie_jar_replaced_cookie_keeps_its_place() {
	mut j := new_cookie_jar()
	j.set_cookies('https://example.com/', cookie_jar_response_cookies(['a=1', 'b=1']))
	j.set_cookies('https://example.com/', cookie_jar_response_cookies(['a=2']))
	assert j.cookies_header('https://example.com/') == 'a=2; b=1'
	// A cookie that was deleted starts again at the end.
	j.set_cookies('https://example.com/', cookie_jar_response_cookies(['a=; Max-Age=0', 'a=3']))
	assert j.cookies_header('https://example.com/') == 'b=1; a=3'
	// The same holds for a deletion through a past `Expires`.
	past := 'Expires=Thu, 01 Jan 1998 00:00:00 GMT'
	j.set_cookies('https://example.com/', cookie_jar_response_cookies(['b=; ${past}', 'b=4']))
	assert j.cookies_header('https://example.com/') == 'a=3; b=4'
	// Max-Age wins over Expires, so this is a replacement.
	j.set_cookies('https://example.com/', cookie_jar_response_cookies([
		'a=5; Max-Age=3600; ${past}',
	]))
	assert j.cookies_header('https://example.com/') == 'a=5; b=4'
}

fn test_cookie_jar_copy_is_independent() {
	mut a := new_cookie_jar()
	a.set_cookies('https://example.com/', cookie_jar_response_cookies(['s=alice', 't=1']))
	mut b := a
	b.set_cookies('https://example.com/', cookie_jar_response_cookies(['s=bob']))
	assert a.cookies_header('https://example.com/') == 's=alice; t=1'
	assert b.cookies_header('https://example.com/') == 's=bob; t=1'
}

fn test_cookie_jar_domain_matching() {
	mut j := new_cookie_jar()
	j.set_cookies('https://www.example.com/', [
		Cookie{ name: 'id', value: 'x', domain: 'example.com' },
	])
	// subdomain matches
	assert j.cookies('https://api.example.com/').len == 1
	// unrelated host does not
	assert j.cookies('https://other.com/').len == 0
}

fn test_cookie_jar_path_matching() {
	mut j := new_cookie_jar()
	j.set_cookies('https://example.com/foo/bar', [
		Cookie{ name: 'p', value: 'v', path: '/foo' },
	])
	assert j.cookies('https://example.com/foo').len == 1
	assert j.cookies('https://example.com/foo/bar').len == 1
	assert j.cookies('https://example.com/foobar').len == 0
	assert j.cookies('https://example.com/').len == 0
}

fn test_cookie_jar_secure() {
	mut j := new_cookie_jar()
	j.set_cookies('https://example.com/', [
		Cookie{ name: 's', value: 'v', secure: true },
	])
	assert j.cookies('https://example.com/').len == 1
	assert j.cookies('http://example.com/').len == 0
}

fn test_cookie_jar_expiry_max_age() {
	mut j := new_cookie_jar()
	j.set_cookies('https://example.com/', [
		Cookie{ name: 'e', value: 'v', max_age: -1 },
	])
	// max_age < 0 deletes immediately
	assert j.cookies('https://example.com/').len == 0
}

fn test_cookie_jar_replace() {
	mut j := new_cookie_jar()
	j.set_cookies('https://example.com/', [Cookie{ name: 'a', value: '1' }])
	j.set_cookies('https://example.com/', [Cookie{ name: 'a', value: '2' }])
	cs := j.cookies('https://example.com/')
	assert cs.len == 1
	assert cs[0].value == '2'
}

fn test_cookie_jar_expired_dropped() {
	mut j := new_cookie_jar()
	j.set_cookies('https://example.com/', [
		Cookie{ name: 'old', value: 'v', expires: time.unix(1) },
	])
	assert j.cookies('https://example.com/').len == 0
}

fn cookie_jar_response_cookies(lines []string) []Cookie {
	fields := lines.map('Set-Cookie: ${it}\r\n').join('')
	response := parse_response('HTTP/1.1 200 OK\r\n${fields}Content-Length: 0\r\n\r\n') or {
		panic(err)
	}
	cookies := response.cookies()
	assert cookies.len == lines.len
	return cookies
}

fn test_cookie_jar_host_only_and_explicit_domain_scope() {
	mut j := new_cookie_jar()
	j.set_cookies('https://EXAMPLE.COM/', cookie_jar_response_cookies([
		'host=secret; Path=/',
		'domain=shared; Domain=.EXAMPLE.COM; Path=/',
	]))
	assert j.cookies_header('https://example.com/') == 'host=secret; domain=shared'
	assert j.cookies_header('https://example.com:8443/') == 'host=secret; domain=shared'
	assert j.cookies_header('https://sub.example.com/') == 'domain=shared'
	assert j.cookies('https://notexample.com/').len == 0
}

fn test_cookie_jar_foreign_domain_cannot_insert_replace_or_delete() {
	for line in [
		'injected=yes; Domain=victim.test; Path=/',
		'sid=attacker; Domain=victim.test; Path=/',
		'sid=; Domain=victim.test; Path=/; Max-Age=0',
		'sid=; Domain=victim.test; Path=/; Expires=Tue, 10 Nov 2009 23:00:00 GMT',
	] {
		mut j := new_cookie_jar()
		j.set_cookies('https://victim.test/', cookie_jar_response_cookies([
			'sid=legitimate; Path=/',
		]))
		j.set_cookies('https://attacker.test/', cookie_jar_response_cookies([line]))
		assert j.cookies_header('https://victim.test/') == 'sid=legitimate', line
		assert j.cookies('https://attacker.test/').len == 0, line
	}
}

fn test_cookie_jar_canonical_domain_replacement_and_deletion() {
	mut j := new_cookie_jar()
	j.set_cookies('https://EXAMPLE.COM/', cookie_jar_response_cookies([
		'sid=first; Domain=.EXAMPLE.COM; Path=/',
	]))
	j.set_cookies('https://example.com/', cookie_jar_response_cookies([
		'sid=second; Domain=example.com; Path=/',
	]))
	assert j.cookies_header('https://example.com/') == 'sid=second'
	assert j.cookies_header('https://sub.example.com/') == 'sid=second'
	j.set_cookies('https://Example.Com/', cookie_jar_response_cookies([
		'sid=; Domain=.EXAMPLE.COM; Path=/; Max-Age=0',
	]))
	assert j.cookies('https://example.com/').len == 0
	assert j.cookies('https://sub.example.com/').len == 0
}

const quoted_cookie_values = [' a', 'a ', ' ', ',', 'a,b', ' a, b ']!

fn test_cookie_jar_quoted_values_survive_a_header_round_trip() {
	for value in quoted_cookie_values {
		mut j := new_cookie_jar()
		j.set_cookies('https://example.com/', cookie_jar_response_cookies([
			'sid="${value}"; Path=/; Secure; HttpOnly',
		]))
		header_value := j.cookies_header('https://example.com/')
		assert header_value == 'sid="${value}"'
		mut header := Header{}
		header.add(.cookie, header_value)
		cookies := read_cookies(header, '')
		assert cookies.len == 1
		assert cookies[0].name == 'sid'
		assert cookies[0].value == value
	}
}

const invalid_cookie_names = ['', 'bad name', 'a;b', 'a=b', 'x\r\nInjected:1']!

fn test_cookie_jar_header_omits_unsafe_names() {
	for name in invalid_cookie_names {
		mut j := new_cookie_jar()
		j.set_cookies('https://example.com/', [
			Cookie{ name: 'safe', value: 'ok' },
			Cookie{ name: name, value: 'injected' },
		])
		assert j.cookies_header('https://example.com/') == 'safe=ok', name.bytes().str()
	}
}

fn test_cookie_jar_header_sanitizes_values_without_adding_cookies() {
	for value, expected in {
		'a\r\nInjected:1': 'aInjected:1'
		'a; admin=1':      'a admin=1'
		'a"b\\c\x00':      'abc'
	} {
		mut j := new_cookie_jar()
		j.set_cookies('https://example.com/', [Cookie{ name: 'sid', value: value }])
		header_value := j.cookies_header('https://example.com/')
		assert !header_value.contains_any('\r\n'), value.bytes().str()
		mut header := Header{}
		header.add(.cookie, header_value)
		cookies := read_cookies(header, '')
		assert cookies.len == 1, value.bytes().str()
		assert cookies[0].name == 'sid'
		assert cookies[0].value == expected, value.bytes().str()
	}
}

fn test_cookie_jar_matches_escaped_paths() {
	mut j := new_cookie_jar()
	j.set_cookies('https://example.com/foo%20bar/login', cookie_jar_response_cookies([
		'sid=value; Path=/foo%20bar',
	]))
	assert j.cookies_header('https://example.com/foo%20bar') == 'sid=value'
	assert j.cookies_header('https://example.com/foo%20bar/account') == 'sid=value'
	assert j.cookies('https://example.com/foo%2520bar').len == 0
	assert j.cookies('https://example.com/foo%20barista').len == 0
}

fn test_cookie_jar_encoded_slash_is_not_a_path_boundary() {
	mut j := new_cookie_jar()
	j.set_cookies('https://example.com/a/login', cookie_jar_response_cookies([
		'sid=value; Path=/a',
	]))
	assert j.cookies_header('https://example.com/a/b') == 'sid=value'
	assert j.cookies('https://example.com/a%2Fb').len == 0
}

fn test_cookie_jar_default_path_preserves_encoded_slashes() {
	mut j := new_cookie_jar()
	j.set_cookies('https://example.com/a%2Fb/login', cookie_jar_response_cookies(['sid=value']))
	assert j.cookies_header('https://example.com/a%2Fb/account') == 'sid=value'
	assert j.cookies('https://example.com/a/b/account').len == 0
	assert j.cookies('https://example.com/a%2Fbc/account').len == 0
	// The encoded slash cannot turn a single path segment into a directory.
	mut root := new_cookie_jar()
	root.set_cookies('https://example.com/a%2Fb', cookie_jar_response_cookies(['sid=value']))
	assert root.cookies_header('https://example.com/elsewhere') == 'sid=value'
}

const default_cookie_path_attributes = ['', '; Path=', '; Path=relative']!

fn test_cookie_jar_missing_empty_and_relative_paths_use_the_default() {
	for path_attribute in default_cookie_path_attributes {
		mut j := new_cookie_jar()
		j.set_cookies('https://example.com/app/login', cookie_jar_response_cookies([
			'sid=value${path_attribute}',
		]))
		assert j.cookies_header('https://example.com/app') == 'sid=value', path_attribute
		assert j.cookies_header('https://example.com/app/account') == 'sid=value', path_attribute
		assert j.cookies('https://example.com/application').len == 0, path_attribute
		assert j.cookies('https://example.com/').len == 0, path_attribute
	}
}

const malformed_cookie_domains = ['.', '..', '..example.com', 'example.com.']!

fn test_cookie_jar_malformed_domains_cannot_insert_replace_or_delete() {
	for domain in malformed_cookie_domains {
		origin := if domain in ['.', '..'] {
			'https://evil.example./'
		} else {
			'https://example.com./'
		}
		for operation in ['sid=attacker', 'sid=; Max-Age=0',
			'sid=; Expires=Tue, 10 Nov 2009 23:00:00 GMT'] {
			mut j := new_cookie_jar()
			j.set_cookies(origin, cookie_jar_response_cookies(['sid=legitimate; Path=/']))
			line := '${operation}; Domain=${domain}; Path=/'
			j.set_cookies(origin, cookie_jar_response_cookies([line]))
			assert j.cookies_header(origin) == 'sid=legitimate', line
			assert j.cookies('https://victim.test/').len == 0, line
		}
	}
}

fn test_cookie_jar_ipv4_domains_require_an_exact_match() {
	mut j := new_cookie_jar()
	j.set_cookies('https://127.0.0.1:8443/', cookie_jar_response_cookies([
		'host=only; Path=/',
		'exact=only; Domain=127.0.0.1; Path=/',
		'suffix=rejected; Domain=0.1; Path=/',
	]))
	assert j.cookies_header('https://127.0.0.1/') == 'host=only; exact=only'
	assert j.cookies('https://sub.127.0.0.1/').len == 0
	assert j.cookies('https://10.0.0.1/').len == 0
}

fn test_cookie_jar_rejects_invalid_and_non_http_urls() {
	for raw_url in ['', '/', '/relative/path', 'example.com', 'ftp://example.com/',
		'https:///missing-host', 'https:example.com', 'http://', 'https://example.com:bad/',
		'https://example.com/%zz', 'https://[::1'] {
		mut j := new_cookie_jar()
		j.set_cookies('https://example.com/', cookie_jar_response_cookies(['sid=legitimate; Path=/']))
		j.set_cookies(raw_url, cookie_jar_response_cookies([
			'sid=attacker; Domain=example.com; Path=/',
			'injected=yes; Path=/',
		]))
		assert j.cookies_header('https://example.com/') == 'sid=legitimate', raw_url
		assert j.cookies(raw_url).len == 0, raw_url
		assert j.cookies('https://victim.test/').len == 0, raw_url
		j.set_cookies(raw_url, cookie_jar_response_cookies([
			'sid=; Domain=example.com; Path=/; Max-Age=0',
		]))
		assert j.cookies_header('https://example.com/') == 'sid=legitimate', raw_url
	}
}

fn test_cookie_jar_ipv6_domains_ignore_brackets_and_ports() {
	mut j := new_cookie_jar()
	j.set_cookies('http://[::1]:8080/', cookie_jar_response_cookies([
		'host=only; Path=/',
		'exact=only; Domain=::1; Path=/',
	]))
	assert j.cookies_header('http://[::1]:9090/') == 'host=only; exact=only'
	assert j.cookies_header('https://[::1]/') == 'host=only; exact=only'
	assert j.cookies('http://[::2]:8080/').len == 0
}

fn test_cookie_jar_ipv6_zone_identifiers_remain_case_sensitive() {
	mut j := new_cookie_jar()
	j.set_cookies('http://[FE80::1%25ETH0]:8080/', cookie_jar_response_cookies([
		'host=only; Path=/',
		'exact=only; Domain=fe80::1%ETH0; Path=/',
	]))
	assert j.cookies_header('http://[fe80::1%25ETH0]/') == 'host=only; exact=only'
	assert j.cookies('http://[fe80::1%25eth0]/').len == 0
}

const trailing_dot_targets = ['https://example.com/', 'https://EXAMPLE.COM./',
	'http://example.com.:8080/']!

const trailing_dot_origins = ['https://EXAMPLE.COM./', 'https://example.com/']!

fn test_cookie_jar_normalizes_one_trailing_hostname_dot() {
	for origin in trailing_dot_origins {
		mut j := new_cookie_jar()
		j.set_cookies(origin, cookie_jar_response_cookies([
			'host=only; Path=/',
			'domain=shared; Domain=example.com; Path=/',
		]))
		for target in trailing_dot_targets {
			assert j.cookies_header(target) == 'host=only; domain=shared', '${origin} -> ${target}'
		}
		assert j.cookies_header('https://sub.example.com./') == 'domain=shared'
	}
}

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
	mut out := strings.new_builder(prefix.len + 1 + suffix.len + 1)
	out.write_string(prefix)
	out.write_u8(b)
	out.write_string(suffix)
	return out.str()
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

fn receive_test_bytes(text string) []u8 {
	// Callers only read these bytes; a copy is safe here.
	return text.bytes()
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
	n := copy(mut buf, receive_test_bytes(s.text)[s.place..end])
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

const test_redirect_codes = [301, 302, 303, 307, 308]!

fn test_redirect() {
	for code in test_redirect_codes {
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

const test_error_response_bodies = ['', 'échec\n<failure>']!

fn test_error_response_preserves_body_and_counts_bytes() {
	for body in test_error_response_bodies {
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

const strip_prefix_empty_paths = ['/api', '/api?', '/api?x=1']!

fn test_strip_prefix_normalizes_empty_path() {
	mut h := strip_prefix('/api', DummyHandler{})
	for url in strip_prefix_empty_paths {
		assert h.handle(Request{ url: url }).body == '/' + url['/api'.len..]
	}
}

const strip_prefix_encoded_urls = ['/other?next=/api', '/%61pi/foo', '/api%2Ffoo', '/api/%zz']!

fn test_strip_prefix_does_not_match_query_or_escaped_prefix() {
	mut h := strip_prefix('/api', DummyHandler{})
	for url in strip_prefix_encoded_urls {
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

const empty_prefix_urls = ['', '/?x=1', '/%zz', 'https://example.com/']!

fn test_strip_prefix_empty_prefix_preserves_request() {
	mut h := strip_prefix('', DummyHandler{})
	for url in empty_prefix_urls {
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

const test_response_versions = ['1.0', '1.1', '2.0']!
const test_reason_phrases = ['', 'Custom status']!

fn test_dump_response_body_switch_preserves_header_prefix() {
	for version in test_response_versions {
		for reason in test_reason_phrases {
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

const test_header_split_modes = [false, true]!
const test_body_copy_limits = [i64(-1), 0, 1, 8192, 16384, 32768, 50000, 100000, 150000, 200000,
	250000]!

fn test_receive_all_data_copy_limit_preserves_headers_and_caps_body() {
	body := u8(`x`).repeat(200_000)
	body_bytes := receive_test_bytes(body)
	headers := 'HTTP/1.1 200 OK\r\nContent-Length: ${body.len}\r\nContent-Type: text/plain\r\n\r\n'
	mut body_parts := []string{}
	for offset := 1024; offset < body.len; offset += 16000 {
		end := if offset + 16000 < body.len { offset + 16000 } else { body.len }
		body_parts << body[offset..end]
	}
	for split_headers in test_header_split_modes {
		mut parts := if split_headers {
			[headers[..headers.len - 2], headers[headers.len - 2..] + body[..1024]]
		} else {
			[headers + body[..1024]]
		}
		parts << body_parts
		for limit in test_body_copy_limits {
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

const test_chunked_copy_limits = [i64(-1), 0, 1, 6, 10, 100]!

fn test_receive_all_data_chunked_copy_limit_counts_decoded_bytes() {
	for limit in test_chunked_copy_limits {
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

const test_content_encodings = ['gzip', 'deflate', 'br']!
const test_chunked_modes = [true, false]!
const test_full_decode_limits = [i64(65536), -1, 0]!

const test_compressed_bodies = ['hello', 'hello'.repeat(200)]!

fn test_receive_all_data_copy_limit_preserves_content_encoding() ! {
	for encoding in test_content_encodings {
		if encoding == 'br' && !brotli.is_available() {
			eprintln('skipping Brotli receive test; libbrotli is not available')
			continue
		}
		for body in test_compressed_bodies {
			input := receive_test_bytes(body)
			compressed := match encoding {
				'gzip' { gzip.compress(input)! }
				'deflate' { zlib.compress(input)! }
				else { brotli.compress(input)! }
			}
			for is_chunked in test_chunked_modes {
				// An ample limit must retain the same content decoding as unlimited reads.
				for limit in test_full_decode_limits {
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
	compressed := gzip.compress(receive_test_bytes(body))!
	partial := compressed[..compressed.len - 4].bytestr()
	headers := 'HTTP/1.1 200 OK\r\nContent-Length: ${compressed.len * 2}\r\nContent-Encoding: gzip\r\n\r\n'
	mut fixture := ReceiveAllDataFixture{
		parts: [headers + partial]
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
	assert resp.body == partial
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
	assert receive_test_bytes(resp.body) == []u8{len: 65536}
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
	n := copy(mut buffer, receive_test_bytes(source.text)[source.position..])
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
