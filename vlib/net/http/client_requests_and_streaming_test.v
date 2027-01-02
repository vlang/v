import bytes
import net.http
import io
import net
import time
import strings

const header_terminator = '\r\n\r\n'.bytes()

// Names that are not valid HTTP field names (an RFC 9110 `token`). The first
// five are the rows of issue #29970: empty, space, `=`, control byte and
// non-ASCII. The lowercase ones would visibly change if they were
// canonicalised instead of being returned as they are.
const invalid_names = [
	'',
	'X Custom',
	'X=C',
	'X-\x01Y',
	'X-\xc3\xa9',
	'x custom',
	'x=c',
	'x-\x01y',
	'x-\xc3\xa9',
	' accept',
	'accept ',
	'accept:',
	'accept\tencoding',
	'x-a\r\nx-b',
	'x-a\nx-b',
	'x-a: 1\r\nx-b',
	'x-\x00',
	'x-\x7f',
	'x-\xff',
	'x(y)',
	'x/y',
	'x@y',
	'"x"',
]

// is_tchar is the `tchar` rule of RFC 9110, written out independently of the module.
fn is_tchar(b u8) bool {
	return b.is_alnum() || r"!#$%&'*+-.^_`|~".contains_u8(b)
}

fn test_canonical_header_key_returns_an_invalid_name_unchanged() {
	for name in invalid_names {
		assert http.canonical_header_key(name) == name, 'name bytes: ${name.bytes()}'
	}
}

fn test_canonical_header_key_accepts_a_valid_name_in_any_case() {
	expected := {
		'accept-encoding':     'Accept-Encoding'
		'ACCEPT-ENCODING':     'Accept-Encoding'
		'Accept-Encoding':     'Accept-Encoding'
		'aCCEPT-eNCODING':     'Accept-Encoding'
		'content-type':        'Content-Type'
		'CONTENT-TYPE':        'Content-Type'
		'host':                'Host'
		'HOST':                'Host'
		'uSER-aGENT':          'User-Agent'
		'if-modified-SINCE':   'If-Modified-Since'
		'x-custom-header':     'X-Custom-Header'
		'X-CUSTOM-HEADER':     'X-Custom-Header'
		'x-Custom-HEADER':     'X-Custom-Header'
		'x-request-id':        'X-Request-Id'
		'a':                   'A'
		'x_custom':            'X_custom'
		'X_CUSTOM':            'X_custom'
		'x.y!z':               'X.y!z'
		'a--b':                'A--B'
		'-a':                  '-A'
		'x-1abc':              'X-1abc'
		'1abc-def':            '1abc-Def'
		r"x-!#$%&'*+.^_`|~-y": r"X-!#$%&'*+.^_`|~-Y"
	}
	for name, want in expected {
		assert http.canonical_header_key(name) == want, name
		// The canonical form is a fixed point.
		assert http.canonical_header_key(want) == want, want
	}
}

// The spelling is the one the module already writes for `canonicalize: true`,
// also for the well known names that are not plain Title-Case.
fn test_canonical_header_key_matches_render_canonicalize() {
	names := ['accept', 'Content-Type', 'etag', 'ETAG', 'dnt', 'te', 'www-authenticate',
		'x-xss-protection', 'sec-websocket-key', 'sec-websocket-accept', 'x-custom', 'X_CUSTOM']
	for name in names {
		mut h := http.new_header()
		h.add_custom(name, 'v')!
		want := '${http.canonical_header_key(name)}: v\r\n'
		assert h.render(version: .v1_1, canonicalize: true) == want, name
	}
}

// Every byte is either canonicalised, or makes the name invalid, and that
// is decided exactly as `add_custom` decides to accept or to reject the name.
fn test_canonical_header_key_treats_each_byte_as_add_custom_does() {
	for i in 0 .. 256 {
		b := u8(i)
		name := [u8(`x`), b, `y`].bytestr()
		got := http.canonical_header_key(name)
		mut h := http.new_header()
		if is_tchar(b) {
			want := if b == `-` { 'X-Y' } else { 'X' + [b].bytestr().to_lower() + 'y' }
			assert got == want, 'byte ${i}'
			h.add_custom(name, 'v') or { assert false, 'add_custom rejected byte ${i}' }
		} else {
			assert got == name, 'byte ${i}'
			h.add_custom(name, 'v') or { continue }
			assert false, 'add_custom accepted byte ${i}'
		}
	}
}

// An invalid name still does not get into a Header: nothing checks the name
// again when the header is rendered or sent.
fn test_add_custom_and_set_custom_still_reject_an_invalid_name() {
	for name in invalid_names {
		mut h := http.new_header()
		mut rejected := 0
		h.add_custom(name, 'v') or {
			assert err.msg().starts_with('Invalid header key')
			rejected++
		}
		h.set_custom(name, 'v') or {
			assert err.msg().starts_with('Invalid header key')
			rejected++
		}
		assert rejected == 2, 'name bytes: ${name.bytes()}'
		assert h.keys().len == 0
		assert h.render() == ''
		mut kvs := map[string]string{}
		kvs[name] = 'v'
		if _ := http.new_custom_header_from_map(kvs) {
			assert false, 'new_custom_header_from_map accepted name bytes: ${name.bytes()}'
		}
	}
}

// RFC 9110 section 5.6.2: token = 1*tchar. A cookie-name is a token (RFC 6265 section 4.1.1).
const token_punctuation = "!#$%&'*+-.^_`|~"
const token_alphanumerics = '0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz'
// The delimiters that RFC 9110 excludes from a token.
const separators = '"(),/:;<=>?@[\\]{}'

fn cookie_str(name string) string {
	return http.Cookie{
		name:  name
		value: 'v'
	}.str()
}

const reported_cookie_names = ['a b', 'a;b', 'a,b', 'a=b', 'a\tb']!

fn test_str_drops_the_reported_names() {
	// https://github.com/vlang/v/issues/29965
	for name in reported_cookie_names {
		assert cookie_str(name) == '', 'name: ${name.bytes().hex()}'
	}
}

fn test_str_drops_a_name_with_any_separator() {
	assert separators.len == 17
	for sep in separators {
		s := sep.ascii_str()
		for name in [s, s + 'a', 'a' + s, 'a' + s + 'b']! {
			assert cookie_str(name) == '', 'name: ${name}'
		}
	}
}

fn test_str_writes_every_token_character() {
	assert token_punctuation.len == 15
	for p in token_punctuation {
		s := p.ascii_str()
		for name in [s, s + 'a', 'a' + s, 'a' + s + 'b']! {
			assert cookie_str(name) == '${name}=v'
		}
	}
	assert cookie_str(token_punctuation) == '${token_punctuation}=v'
	assert cookie_str(token_alphanumerics) == '${token_alphanumerics}=v'
}

fn test_str_writes_a_name_only_when_every_byte_is_a_token_character() {
	token_chars := token_punctuation + token_alphanumerics
	assert token_chars.len == 77
	mut written := 0
	for i in 0 .. 256 {
		b := u8(i)
		name := [u8(`a`), b, `z`].bytestr()
		alone := [b].bytestr()
		if token_chars.contains_u8(b) {
			assert cookie_str(name) == '${name}=v'
			assert cookie_str(alone) == '${alone}=v'
			written++
		} else {
			assert cookie_str(name) == '', 'byte: ${i}'
			assert cookie_str(alone) == '', 'byte: ${i}'
		}
	}
	assert written == 77
}

const non_token_cookie_names = ['', ' ', 'a\nb', 'a\rb', 'a\r\nInjected: 1', 'a\x00b', 'a\x1fb',
	'a\x7fb', 'a\x80b', 'a\xffb', 'ключ', 'naïve', '日本']!

fn test_str_drops_control_and_non_ascii_names() {
	for name in non_token_cookie_names {
		assert cookie_str(name) == '', 'name: ${name.bytes().hex()}'
	}
}

fn test_str_writes_nothing_at_all_for_an_invalid_name() {
	attributes := http.Cookie{
		name:      'a;b'
		value:     'v'
		path:      '/'
		domain:    'example.com'
		max_age:   60
		secure:    true
		http_only: true
		same_site: .same_site_strict_mode
	}
	assert attributes.str() == ''
	valid := http.Cookie{
		...attributes
		name: 'a.b'
	}
	assert valid.str().starts_with('a.b=v; ')
}

// Reading stays more lenient than writing: a name of visible ASCII bytes that a peer
// sent is returned, although `str()` would not write it.
const readable_names = ['foo[bar]', 'a:b', 'a/b', 'a@b', 'a,b', '(a)', '{a}', 'a?b', '<a>', 'a"b',
	'a\\b', 'tok.en-1_~']
const unreadable_names = ['', 'a b', 'a\tb', 'a\x00b', 'a\x7fb', 'a\x80b', 'ключ']

fn test_read_cookies_keeps_visible_ascii_names() {
	for name in readable_names {
		cookies := http.read_cookies(http.new_header(key: .cookie, value: '${name}=v'), '')
		assert cookies.len == 1, 'name: ${name}'
		assert cookies[0].name == name
		assert cookies[0].value == 'v'
	}
	for name in unreadable_names {
		cookies := http.read_cookies(http.new_header(key: .cookie, value: '${name}=v'), '')
		assert cookies.len == 0, 'name: ${name.bytes().hex()}'
	}
	// `;` and `=` end a name, so neither reaches the name check; `a b` is dropped.
	header := http.new_header(key: .cookie, value: 'foo[bar]=1; a b=2; a:b=3; c=d=e; ok=4')
	cookies := http.read_cookies(header, '')
	assert cookies.map('${it.name} ${it.value}') == ['foo[bar] 1', 'a:b 3', 'c d=e', 'ok 4']
	filtered := http.read_cookies(header, 'a:b')
	assert filtered.len == 1
	assert filtered[0].value == '3'
}

fn test_set_cookie_parsing_keeps_visible_ascii_names() {
	for name in readable_names {
		response := http.Response{
			header: http.new_header(key: .set_cookie, value: '${name}=v; Path=/')
		}
		cookies := response.cookies()
		assert cookies.len == 1, 'name: ${name}'
		assert cookies[0].name == name
		assert cookies[0].value == 'v'
		assert cookies[0].path == '/'
	}
	for name in unreadable_names {
		response := http.Response{
			header: http.new_header(key: .set_cookie, value: '${name}=v; Path=/')
		}
		assert response.cookies().len == 0, 'name: ${name.bytes().hex()}'
	}
}

fn request_cookie_value(req http.Request, name string) string {
	if cookie := req.cookie(name) {
		return cookie.value
	}
	return '<none>'
}

fn test_request_cookies_keep_visible_ascii_names() {
	head := 'GET / HTTP/1.1\r\nHost: example.com\r\nCookie: foo[bar]=1; a:b=2; a b=3\r\n\r\n'
	req := http.parse_request_head_str(head)!
	assert request_cookie_value(req, 'foo[bar]') == '1'
	assert request_cookie_value(req, 'a:b') == '2'
	assert request_cookie_value(req, 'a b') == '<none>'
}

fn test_a_cookie_read_with_a_non_token_name_is_not_written_back() {
	response := http.Response{
		header: http.new_header(key: .set_cookie, value: 'foo[bar]=v; Path=/')
	}
	cookies := response.cookies()
	assert cookies.len == 1
	assert cookies[0].str() == ''
}

// The expected results are the ones of Go's net/http `sanitizeCookiePath` /
// `validCookiePathByte`, which this module ported: bytes with 0x20 <= b < 0x7f
// are kept, `;` is dropped because it is the Set-Cookie attribute separator,
// and `!` is a valid path byte (0x21).
struct CookieStrCase {
	name    string // the cookie name
	path    string // the path given to the cookie
	written string // what `str()` serializes for the whole cookie
}

const cookie_str_cases = [
	CookieStrCase{ name: 'c', path: '', written: 'c=v' },
	CookieStrCase{ name: 'c', path: '/docs', written: 'c=v; Path=/docs' },
	CookieStrCase{ name: 'c', path: '/dir/sub', written: 'c=v; Path=/dir/sub' },
	CookieStrCase{ name: 'c', path: '/', written: 'c=v; Path=/' },
	// `;` is the attribute separator: it must not be emitted
	CookieStrCase{ name: 'c', path: '/a;b=c', written: 'c=v; Path=/ab=c' },
	CookieStrCase{
		name:    'c'
		path:    '/x; Domain=.example.net'
		written: 'c=v; Path=/x Domain=.example.net'
	},
	// `;` alone is dropped entirely, and the attribute is still emitted
	CookieStrCase{ name: 'c', path: ';', written: 'c=v; Path=' },
	// `!` is a valid path byte (0x21): it is preserved
	CookieStrCase{ name: 'c', path: '/a!b', written: 'c=v; Path=/a!b' },
	CookieStrCase{ name: 'c', path: '/!a', written: 'c=v; Path=/!a' },
	// other bytes the predicate rejects are dropped, as in Go
	CookieStrCase{ name: 'c', path: '\x00a\tb\r\nc', written: 'c=v; Path=abc' },
	CookieStrCase{ name: 'c', path: 'é', written: 'c=v; Path=' },
	CookieStrCase{ name: 'c', path: 'a\x7fb', written: 'c=v; Path=ab' },
	// a path that makes an invalid cookie name still emits nothing
	CookieStrCase{ name: 'a b', path: '/docs', written: '' },
]

fn test_str_serializes_the_sanitized_cookie_path() {
	for case in cookie_str_cases {
		cookie := http.Cookie{
			name:  case.name
			value: 'v'
			path:  case.path
		}
		assert cookie.str() == case.written
	}
}

// regression: `;` must never reach a serialized Path attribute, where any
// Set-Cookie reader would parse it as an injected attribute
fn test_str_never_injects_attributes_through_the_path() {
	cookie := http.Cookie{
		name:  'session'
		value: 'v'
		path:  '/x; HttpOnly; Domain=.example.net'
	}
	raw := cookie.str()
	assert raw == 'session=v; Path=/x HttpOnly Domain=.example.net'
	// the only `;` on the wire is the separator after the value
	assert raw.count(';') == 1
}

struct SameSiteWriteCase {
	same_site http.SameSite
	attribute string
}

struct SameSiteReadCase {
	line      string        // a Set-Cookie header value, as received
	same_site http.SameSite // the mode the parser assigns to it
	rewritten string        // what the parsed cookie serialises back to
}

// Only Lax, Strict and None have a serialisation. `SameSite` is not a valid attribute
// without a value, and the default mode is what a client assumes when it is absent.
const same_site_write_cases = [
	SameSiteWriteCase{
		same_site: .same_site_not_set
		attribute: ''
	},
	SameSiteWriteCase{
		same_site: .same_site_default_mode
		attribute: ''
	},
	SameSiteWriteCase{
		same_site: .same_site_lax_mode
		attribute: '; SameSite=Lax'
	},
	SameSiteWriteCase{
		same_site: .same_site_strict_mode
		attribute: '; SameSite=Strict'
	},
	SameSiteWriteCase{
		same_site: .same_site_none_mode
		attribute: '; SameSite=None'
	},
]

const same_site_read_cases = [
	SameSiteReadCase{
		line:      'c=v'
		same_site: .same_site_not_set
		rewritten: 'c=v'
	},
	SameSiteReadCase{
		line:      'c=v; SameSite'
		same_site: .same_site_default_mode
		rewritten: 'c=v'
	},
	SameSiteReadCase{
		line:      'c=v; SameSite='
		same_site: .same_site_default_mode
		rewritten: 'c=v'
	},
	SameSiteReadCase{
		line:      'c=v; SameSite=xyz'
		same_site: .same_site_default_mode
		rewritten: 'c=v'
	},
	SameSiteReadCase{
		line:      'c=v; Secure; SameSite; HttpOnly'
		same_site: .same_site_default_mode
		rewritten: 'c=v; HttpOnly; Secure'
	},
	SameSiteReadCase{
		line:      'c=v; SameSite=Lax'
		same_site: .same_site_lax_mode
		rewritten: 'c=v; SameSite=Lax'
	},
	SameSiteReadCase{
		line:      'c=v; samesite=LAX'
		same_site: .same_site_lax_mode
		rewritten: 'c=v; SameSite=Lax'
	},
	SameSiteReadCase{
		line:      'c=v; SameSite=Strict'
		same_site: .same_site_strict_mode
		rewritten: 'c=v; SameSite=Strict'
	},
	SameSiteReadCase{
		line:      'c=v; SameSite=None; Secure'
		same_site: .same_site_none_mode
		rewritten: 'c=v; Secure; SameSite=None'
	},
]

// parse_set_cookie parses one Set-Cookie header value the way a client reads a response.
fn parse_set_cookie(line string) http.Cookie {
	mut header := http.new_header()
	header.add(.set_cookie, line)
	cookies := http.Response{
		header: header
	}.cookies()
	assert cookies.len == 1, line
	return cookies[0]
}

fn test_cookie_str_writes_same_site_only_with_a_value() {
	for tc in same_site_write_cases {
		bare := http.Cookie{
			name:      'c'
			value:     'v'
			same_site: tc.same_site
		}
		assert bare.str() == 'c=v${tc.attribute}', tc.same_site.str()
		// The attribute stays last, and the other attributes are written either way.
		full := http.Cookie{
			name:      'c'
			value:     'v'
			http_only: true
			secure:    true
			same_site: tc.same_site
		}
		assert full.str() == 'c=v; HttpOnly; Secure${tc.attribute}', tc.same_site.str()
	}
}

fn test_cookie_str_never_writes_a_bare_same_site_attribute() {
	for tc in same_site_write_cases {
		cookie := http.Cookie{
			name:      'c'
			value:     'v'
			same_site: tc.same_site
		}
		for attribute in cookie.str().split('; ')[1..] {
			assert attribute.starts_with('SameSite='), '${tc.same_site}: `${attribute}`'
			assert attribute.len > 'SameSite='.len, '${tc.same_site}: `${attribute}`'
		}
	}
}

fn test_set_cookie_same_site_is_parsed_and_serialised_back() {
	for tc in same_site_read_cases {
		cookie := parse_set_cookie(tc.line)
		assert cookie.same_site == tc.same_site, tc.line
		assert cookie.str() == tc.rewritten, tc.line
		// The serialised form is stable: a second trip writes the same header value.
		again := parse_set_cookie(tc.rewritten)
		assert again.str() == tc.rewritten, tc.line
		// A mode that has a value survives the trip. The default mode has none, so it
		// comes back as an absent attribute, which a client treats the same way.
		if tc.same_site == .same_site_default_mode {
			assert again.same_site == .same_site_not_set, tc.line
		} else {
			assert again.same_site == tc.same_site, tc.line
		}
	}
}

fn cookie_pairs(line string) []string {
	h := http.new_header(key: .cookie, value: line)
	return http.read_cookies(h, '').map('${it.name}=${it.value}')
}

fn test_read_cookies_skips_an_empty_part_between_semicolons() {
	assert cookie_pairs('a=1;;b=2') == ['a=1', 'b=2']
	assert cookie_pairs('a=1;;;b=2;;') == ['a=1', 'b=2']
}

fn test_read_cookies_skips_a_leading_semicolon() {
	assert cookie_pairs(';a=1') == ['a=1']
	assert cookie_pairs(';;a=1; b=2') == ['a=1', 'b=2']
}

fn test_read_cookies_keeps_separated_pairs() {
	assert cookie_pairs('a=1; ;b=2') == ['a=1', 'b=2']
	assert cookie_pairs('a=1;b=2') == ['a=1', 'b=2']
	assert cookie_pairs('a=1') == ['a=1']
	assert cookie_pairs(';') == []string{}
}

struct CookieValueCase {
	value   string // the value given to the cookie
	written string // what `sanitize_cookie_value` returns and `str()` writes after `name=`
	read    string // the value a reader gets back from `written`
}

// The expected results are the ones of Go's net/http `sanitizeCookieValue`:
// invalid bytes are dropped, and what is left is wrapped in double quotes
// when it contains a space or a comma.
const cookie_value_cases = [
	CookieValueCase{ value: 'a z', written: '"a z"', read: 'a z' },
	CookieValueCase{ value: 'a"b', written: 'ab', read: 'ab' },
	CookieValueCase{ value: 'é', written: '', read: '' },
	CookieValueCase{ value: 'a;b', written: 'ab', read: 'ab' },
	CookieValueCase{ value: 'a,b', written: '"a,b"', read: 'a,b' },
	// a space or a comma at either end
	CookieValueCase{ value: ' z', written: '" z"', read: ' z' },
	CookieValueCase{ value: 'a ', written: '"a "', read: 'a ' },
	CookieValueCase{ value: ' ', written: '" "', read: ' ' },
	CookieValueCase{ value: ',z', written: '",z"', read: ',z' },
	CookieValueCase{ value: 'a,', written: '"a,"', read: 'a,' },
	CookieValueCase{ value: ',', written: '","', read: ',' },
	// more than one space or comma
	CookieValueCase{ value: 'a b c', written: '"a b c"', read: 'a b c' },
	CookieValueCase{ value: 'a, b', written: '"a, b"', read: 'a, b' },
	// bytes that are not allowed in a cookie value are dropped
	CookieValueCase{ value: 'a\\b', written: 'ab', read: 'ab' },
	CookieValueCase{ value: '\x00a\tb\r\nc', written: 'abc', read: 'abc' },
	CookieValueCase{ value: 'a\x7fb', written: 'ab', read: 'ab' },
	CookieValueCase{ value: [u8(0), 0x7e, 0x7f, 0x80, 0xff].bytestr(), written: '~', read: '~' },
	CookieValueCase{ value: 'aéb', written: 'ab', read: 'ab' },
	// the quotes are decided on what is left after the invalid bytes are dropped
	CookieValueCase{ value: 'a b,c;d', written: '"a b,cd"', read: 'a b,cd' },
	CookieValueCase{ value: 'a;b c', written: '"ab c"', read: 'ab c' },
	CookieValueCase{ value: '"a z"', written: '"a z"', read: 'a z' },
	CookieValueCase{ value: '"a"', written: 'a', read: 'a' },
	// nothing to quote
	CookieValueCase{ value: '', written: '', read: '' },
	CookieValueCase{ value: '";', written: '', read: '' },
	CookieValueCase{ value: '\t\n', written: '', read: '' },
	CookieValueCase{ value: 'plain', written: 'plain', read: 'plain' },
	CookieValueCase{ value: 'a=b&c=d', written: 'a=b&c=d', read: 'a=b&c=d' },
]

// set_cookie_value returns the value of the cookie `c`, read from a `Set-Cookie: ${line}` response header.
fn set_cookie_value(line string) !string {
	resp := http.parse_response('HTTP/1.1 200 OK\r\nSet-Cookie: ${line}\r\nContent-Length: 0\r\n\r\n')!
	cookies := resp.cookies()
	if cookies.len != 1 || cookies[0].name != 'c' {
		return error('expected the cookie `c` in `Set-Cookie: ${line}`, got ${cookies}')
	}
	return cookies[0].value
}

// cookie_value_from_header returns the value of the cookie `c`, read from a `Cookie: ${line}` request header.
fn cookie_value_from_header(line string) !string {
	req := http.parse_request_head_str('GET / HTTP/1.1\r\nHost: example.com\r\nCookie: ${line}\r\n\r\n')!
	cookie := req.cookie('c') or { return error('no cookie `c` in `Cookie: ${line}`') }
	return cookie.value
}

fn test_sanitize_cookie_value_drops_invalid_bytes_and_quotes_spaces_and_commas() {
	for tt in cookie_value_cases {
		assert http.sanitize_cookie_value(tt.value) == tt.written, 'value: `${tt.value}`'
	}
}

fn test_cookie_str_writes_the_sanitized_value() {
	for tt in cookie_value_cases {
		cookie := http.Cookie{
			name:  'c'
			value: tt.value
		}
		assert cookie.str() == 'c=${tt.written}', 'value: `${tt.value}`'
	}
}

const cookie_values_with_semicolons = ['a;b', 'a; b', ';', 'a;b c', '"a;b"', 'a; Path=/admin']!

fn test_cookie_str_never_writes_a_semicolon_from_the_value() {
	for value in cookie_values_with_semicolons {
		cookie := http.Cookie{
			name:  'c'
			value: value
		}
		assert !cookie.str().contains(';'), 'value: `${value}`'
	}
}

fn test_written_cookie_value_reads_back_as_the_sanitized_value() {
	for tt in cookie_value_cases {
		line := http.Cookie{
			name:  'c'
			value: tt.value
		}.str()
		assert line == 'c=${tt.written}', 'value: `${tt.value}`'
		assert set_cookie_value(line)! == tt.read, 'Set-Cookie: ${line}'
		assert cookie_value_from_header(line)! == tt.read, 'Cookie: ${line}'
		// writing what was read gives the same header again
		again := http.Cookie{
			name:  'c'
			value: tt.read
		}
		assert again.str() == line, 'value: `${tt.value}`'
	}
}

fn test_quoted_cookie_value_is_read_without_its_quotes() {
	assert set_cookie_value('c="a z"')! == 'a z'
	assert set_cookie_value('c="a,b"')! == 'a,b'
	assert set_cookie_value('c=""')! == ''
	assert cookie_value_from_header('c="a z"')! == 'a z'
	assert cookie_value_from_header('c="a,b"')! == 'a,b'
	assert cookie_value_from_header('c=""')! == ''
	// several cookies in one request header
	req := http.parse_request_head_str('GET / HTTP/1.1\r\nHost: example.com\r\nCookie: a="x y"; c="a,b"; d=plain\r\n\r\n')!
	assert req.cookie('a')?.value == 'x y'
	assert req.cookie('c')?.value == 'a,b'
	assert req.cookie('d')?.value == 'plain'
}

fn test_quoted_cookie_value_is_followed_by_the_attributes() {
	line := http.Cookie{
		name:      'c'
		value:     'a z'
		path:      '/p'
		http_only: true
	}.str()
	assert line.starts_with('c="a z"; '), line
	resp := http.parse_response('HTTP/1.1 200 OK\r\nSet-Cookie: ${line}\r\nContent-Length: 0\r\n\r\n')!
	cookies := resp.cookies()
	assert cookies.len == 1
	assert cookies[0].name == 'c'
	assert cookies[0].value == 'a z'
	assert cookies[0].path == '/p'
	assert cookies[0].http_only
}

// RFC 2046 delimits parts only with CRLF, `--` and the boundary,
// so the bare boundary text may appear inside a part.
fn test_parse_multipart_form_keeps_boundary_text_inside_values() {
	boundary := 'XyZ'
	body := '--XyZ\r\nContent-Disposition: form-data; name="note"\r\n\r\nsee XyZ here\r\n--XyZ\r\nContent-Disposition: form-data; name="f"; filename="a.txt"\r\nContent-Type: text/plain\r\n\r\nline --XyZ inside\r\n--XyZ--\r\n'
	form, files := http.parse_multipart_form(body, boundary)
	assert form == {
		'note': 'see XyZ here'
	}
	assert files == {
		'f': [
			http.FileData{
				filename:     'a.txt'
				content_type: 'text/plain'
				data:         'line --XyZ inside'
			},
		]
	}
}

// Unit tests for `http.safe_filename`. No network involved.
fn test_safe_filename_plain_name() ! {
	assert http.safe_filename('photo.jpg')! == 'photo.jpg'
	assert http.safe_filename('...')! == '...'
}

fn test_safe_filename_strips_directories() ! {
	assert http.safe_filename('a/b/c.png')! == 'c.png'
	assert http.safe_filename('C:\\Users\\x\\a.txt')! == 'a.txt'
	assert http.safe_filename('../x')! == 'x'
	assert http.safe_filename('..\\x')! == 'x'
}

fn test_safe_filename_rejects_traversal_and_empty() {
	for bad in ['', '.', '..', 'dir/', '///', 'a/b/..'] {
		http.safe_filename(bad) or {
			assert err.msg() == 'unsafe file name: ${bad}'
			continue
		}
		assert false, 'expected unsafe file name error for `${bad}`'
	}
}

fn test_safe_filename_rejects_nul() {
	bad := 'a' + u8(0).ascii_str() + 'b'
	http.safe_filename(bad) or {
		assert err.msg().starts_with('unsafe file name: ')
		return
	}
	assert false, 'expected unsafe file name error for NUL byte'
}

fn test_detect_empty_is_plain_text() {
	assert http.detect_content_type([]u8{}) == 'text/plain; charset=utf-8'
}

fn detect_string_content_type(text string) string {
	// The detector reads the bytes synchronously; a copy is safe here.
	return http.detect_content_type(text.bytes())
}

fn test_detect_plain_text() {
	assert detect_string_content_type('hello, world') == 'text/plain; charset=utf-8'
	assert detect_string_content_type('line1\nline2\r\nline3') == 'text/plain; charset=utf-8'
}

fn test_detect_html() {
	assert detect_string_content_type('<!DOCTYPE html><html></html>') == 'text/html; charset=utf-8'
	assert detect_string_content_type('  \n<HTML><BODY>') == 'text/html; charset=utf-8'
	assert detect_string_content_type('<!-- comment -->') == 'text/html; charset=utf-8'
}

fn test_detect_html_requires_a_tag_boundary() {
	for body in ['<apple>example</apple>', '<plaintext>text', '<bodyguard>', '<htmlish>', '<p',
		'<html'] {
		assert detect_string_content_type(body) == 'text/plain; charset=utf-8'
	}
	assert detect_string_content_type('\x0c<HTML lang="en">') == 'text/html; charset=utf-8'
}

const utf8_boundary_samples = ['a'.repeat(511) + 'é', 'a'.repeat(510) + '€',
	'a'.repeat(511) + '😀']!

fn test_detect_utf8_across_sniffing_boundary() {
	for text in utf8_boundary_samples {
		assert detect_string_content_type(text) == 'text/plain; charset=utf-8'
	}
	assert detect_string_content_type('a'.repeat(511) + '\xc3') == 'application/octet-stream'
	assert detect_string_content_type('a'.repeat(511) + '\xc3x') == 'application/octet-stream'
}

fn test_detect_xml() {
	assert detect_string_content_type('<?xml version="1.0"?><a/>') == 'text/xml; charset=utf-8'
}

fn test_detect_images() {
	assert http.detect_content_type([u8(0x89), 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A, 0x00]) == 'image/png'
	assert detect_string_content_type('GIF89a') == 'image/gif'
	assert http.detect_content_type([u8(0xFF), 0xD8, 0xFF, 0xE0]) == 'image/jpeg'
	assert detect_string_content_type('BM') == 'image/bmp'
	assert http.detect_content_type([u8(0), 0, 1, 0, 5]) == 'image/x-icon'
}

fn test_detect_documents_and_archives() {
	assert detect_string_content_type('%PDF-1.4') == 'application/pdf'
	assert detect_string_content_type('PK\x03\x04') == 'application/zip'
	assert http.detect_content_type([u8(0), `a`, `s`, `m`, 1, 0, 0, 0]) == 'application/wasm'
}

fn test_detect_utf16_byte_order_marks() {
	assert http.detect_content_type([u8(0xFF), 0xFE, `h`, 0, `i`, 0]) == 'text/plain; charset=utf-16le'
	assert http.detect_content_type([u8(0xFE), 0xFF, 0, `h`, 0, `i`]) == 'text/plain; charset=utf-16be'
	assert http.detect_content_type([u8(0xFF)]) == 'application/octet-stream'
}

fn test_detect_audio_video() {
	assert http.detect_content_type([u8(0xFF), 0xFB, 0x90, 0x64]) == 'audio/mpeg'
	assert detect_string_content_type('ID3\x04\x00') == 'audio/mpeg'
	mp4 := [u8(0), 0, 0, 24, `f`, `t`, `y`, `p`, `i`, `s`, `o`, `m`]
	assert http.detect_content_type(mp4) == 'video/mp4'
}

fn test_detect_binary_falls_back_to_octet_stream() {
	assert http.detect_content_type([u8(0), 1, 2, 3]) == 'application/octet-stream'
	// 0x1F is a control byte: neither text nor any known magic.
	assert http.detect_content_type([u8(0x1F), 0xFF, 0x00]) == 'application/octet-stream'
	// Truncated PNG magic is neither text nor a known signature.
	assert http.detect_content_type([u8(0x89), `P`, `N`]) == 'application/octet-stream'
}

enum RetryTransport {
	direct
	proxy
	pooled
	reused
}

fn retry_test_exchange(mut conn net.TcpConn, disconnect bool, proxy bool, warmup bool) !http.Request {
	defer { conn.close() or {} }
	conn.set_read_timeout(3 * time.second)
	conn.set_write_timeout(3 * time.second)
	mut reader := io.new_buffered_reader(reader: conn)
	if proxy {
		line := reader.read_line()!
		for reader.read_line()! != '' {
		}
		if line == 'GET /stop HTTP/1.1' {
			return http.Request{ url: '/stop' }
		}
		assert line.starts_with('CONNECT ')
		conn.write_string('HTTP/1.1 200 Connection Established\r\n\r\n')!
	}
	mut req := http.parse_request(mut reader)!
	if warmup {
		assert req.url == '/warmup'
		conn.write_string('HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok')!
		req = http.parse_request(mut reader)!
	}
	if req.url == '/stop' {
		return req
	}
	if disconnect {
		if req.method == .head {
			conn.write_string('HTTP/1.')!
		} else {
			conn.write_string('HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\no')!
		}
	} else {
		body := if req.method == .head { '' } else { 'ok' }
		conn.write_string('HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\n${body}')!
	}
	return req
}

fn retry_test_server(mut listener net.TcpListener, disconnect bool, transport RetryTransport, method http.Method, data string) !int {
	defer { listener.close() or {} }
	mut count := 0
	for {
		mut conn := listener.accept()!
		req := retry_test_exchange(mut conn, disconnect && count == 0, transport == .proxy,
			transport == .reused && count == 0)!
		if req.url == '/stop' {
			return count
		}
		assert req.method == method
		assert req.data == data
		count++
	}
	return count
}

fn check_http_retry(method http.Method, transport RetryTransport, budget int, disconnect bool, expected_count int, expected_success bool) ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	listener.set_accept_timeout(3 * time.second)
	addr := '127.0.0.1:${listener.addr()!.port()!}'
	proxy := if transport == .proxy {
		http.new_http_proxy('http://${addr}')!
	} else {
		unsafe { nil }
	}
	data := if method in [.post, .patch, .put] { 'payload' } else { '' }
	server := spawn retry_test_server(mut listener, disconnect, transport, method, data)
	if transport == .reused {
		warmup := http.get('http://${addr}/warmup')!
		assert warmup.status_code == 200
	}
	mut request_failed := false
	res := http.fetch(
		url:                      'http://${addr}/probe'
		method:                   method
		data:                     data
		proxy:                    proxy
		disable_connection_reuse: transport == .direct
		max_retries:              budget
		read_timeout:             3 * time.second
		write_timeout:            3 * time.second
	) or {
		request_failed = true
		http.Response{}
	}

	// Stop only after the client returns so every replay is counted.
	mut stop := net.dial_tcp(addr) or {
		server.wait()!
		return err
	}
	stop.set_write_timeout(3 * time.second)
	stop.write_string('GET /stop HTTP/1.1\r\nHost: localhost\r\n\r\n')!
	stop.close()!
	actual_count := server.wait()!
	assert actual_count == expected_count, '${method} (${transport})'
	assert request_failed != expected_success, '${method} (${transport})'
	if expected_success {
		assert res.status_code == 200
		assert res.body == if method == .head { '' } else { 'ok' }
	}
}

const direct_retry_methods = [http.Method.get, .head, .options, .trace]!

fn test_idempotent_methods_retry_after_response_disconnect() ! {
	for method in direct_retry_methods {
		check_http_retry(method, .direct, 5, true, 2, true)!
	}
	check_http_retry(.put, .proxy, 5, true, 2, true)!
	check_http_retry(.delete, .pooled, 5, true, 2, true)!
}

fn test_non_idempotent_methods_are_not_replayed_after_sending() ! {
	check_http_retry(.post, .direct, 5, true, 1, false)!
	check_http_retry(.patch, .proxy, 5, true, 1, false)!
	check_http_retry(.connect, .direct, 5, true, 1, false)!
	check_http_retry(.post, .pooled, 5, true, 1, false)!
}

fn test_zero_retry_budget_still_sends_initial_request() ! {
	check_http_retry(.get, .reused, 0, true, 1, false)!
	check_http_retry(.get, .direct, 0, true, 1, false)!
	check_http_retry(.get, .proxy, 0, false, 1, true)!
}

fn serve_redirect_response(mut conn net.TcpConn, status http.Status) {
	defer { conn.close() or {} }
	conn.set_read_timeout(5 * time.second)
	mut request := ''
	mut buf := []u8{len: 4096}
	for !request.contains('\r\n\r\n') {
		n := conn.read(mut buf) or { return }
		if n <= 0 { return }
		request += buf[..n].bytestr()
	}
	path := request.split(' ')[1]
	mut body := 'redirect body'
	mut code := int(status)
	mut location := ''
	if path == '/terminal' {
		code = 200
		body = 'terminal body'
	} else if path == '/empty' {
		location = 'Location: \r\n'
	} else if path == '/redirect' {
		location = 'Location: /terminal\r\n'
	}
	response := 'HTTP/1.1 ${code} Status\r\nContent-Length: ${body.len}\r\nConnection: close\r\n${location}\r\n${body}'
	conn.write_string(response) or { panic(err) }
}

fn serve_redirect_fixture(mut listener net.TcpListener, status http.Status) {
	for _ in 0 .. 5 {
		mut conn := listener.accept() or { return }
		serve_redirect_response(mut conn, status)
	}
}

fn reject_unexpected_redirect(_req &http.Request, _n int, _url string) ! {
	return error('redirect callback called')
}

const missing_location_paths = ['/missing', '/empty']!

fn check_redirect_without_location_status(status http.Status) ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	listener.set_accept_timeout(5 * time.second)
	port := listener.addr()!.port()!
	t := spawn serve_redirect_fixture(mut listener, status)
	defer {
		listener.close() or {}
		t.wait()
	}
	for path in missing_location_paths {
		req := http.Request{
			url:         'http://127.0.0.1:${port}${path}'
			on_redirect: reject_unexpected_redirect
		}
		res := req.do()!
		assert res.status() == status
		assert res.body == 'redirect body'
	}
	req := http.Request{
		url:         'http://127.0.0.1:${port}/redirect'
		on_redirect: reject_unexpected_redirect
	}
	if _ := req.do() {
		assert false, 'a real redirect must invoke the callback'
	} else {
		assert err.msg() == 'redirect callback called'
	}
	res := http.get('http://127.0.0.1:${port}/redirect')!
	assert res.status() == .ok
	assert res.body == 'terminal body'
}

const redirect_statuses = [http.Status.moved_permanently, .found, .see_other, .temporary_redirect,
	.permanent_redirect]!

fn test_redirect_without_location() ! {
	for status in redirect_statuses {
		check_redirect_without_location_status(status)!
	}
}

struct StreamingHandler {
	first_sent chan bool = chan bool{cap: 1}
	resume     chan bool = chan bool{cap: 1}
}

fn (h StreamingHandler) handle(req http.Request) http.Response {
	if req.url == '/plain' {
		return http.Response{
			body:        'plain'
			status_code: 200
		}
	}
	if req.url == '/keep-alive-upgrade' {
		return http.Response{
			status_code: 200
			header:      http.new_header(key: .connection, value: 'Keep-Alive, Upgrade')
		}
	}
	if req.url.starts_with('/plain-status/') {
		return http.Response{
			status_code: req.url.all_after_last('/').int()
		}
	}
	if req.url.starts_with('/status/') {
		return http.Response{
			status_code: req.url.all_after_last('/').int()
			stream:      fn (mut writer http.StreamWriter) ! {
				writer.write_string('hello')!
			}
		}
	}
	mut header := http.new_header(key: .content_type, value: 'text/event-stream')
	return http.Response{
		status_code: 200
		header:      header
		stream:      fn [h] (mut writer http.StreamWriter) ! {
			writer.write_event(http.SSEEvent{ event: 'first', data: 'one' })!
			// Keep the stream open until the other connection has been answered.
			h.first_sent <- true
			select {
				_ := <-h.resume {
				}
				2 * time.second {
					return error('stream was not released')
				}
			}
			writer.write_event(http.SSEEvent{ event: 'second', data: 'two\nlines' })!
		}
	}
}

const answer_limit = time.second

fn read_all(mut conn net.TcpConn) string {
	mut all := []u8{}
	mut buffer := []u8{len: 1024}
	for {
		n := conn.read(mut buffer) or { break }
		if n <= 0 {
			break
		}
		all << buffer[..n]
	}
	return all.bytestr()
}

fn start_server(handler StreamingHandler) !(&http.Server, thread, string) {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	address := listener.addr()!.str()
	ready := chan bool{cap: 1}
	mut server := &http.Server{
		addr:                 address
		listener:             listener
		handler:              handler
		worker_num:           2
		accept_timeout:       100 * time.millisecond
		show_startup_message: false
		on_running:           fn [ready] (mut server http.Server) {
			ready <- true
		}
	}
	serving := spawn server.listen_and_serve()
	select {
		_ := <-ready {
		}
		5 * time.second {
			server.close()
			return error('streaming test server did not start')
		}
	}
	return server, serving, address
}

fn request(address string, raw string) !string {
	mut conn := net.dial_tcp(address)!
	defer {
		conn.close() or {}
	}
	conn.set_read_timeout(5 * time.second)
	conn.write_string(raw)!
	return read_all(mut conn)
}

fn test_a_handler_streams_its_body_on_its_connection() {
	handler := StreamingHandler{}
	mut server, serving, address := start_server(handler)!
	defer {
		server.close()
		serving.wait()
	}
	mut conn := net.dial_tcp(address)!
	defer { conn.close() or {} }
	conn.set_read_timeout(5 * time.second)
	conn.write_string('GET /events HTTP/1.1\r\nHost: test\r\n\r\n')!
	select {
		_ := <-handler.first_sent {
		}
		5 * time.second {
			assert false, 'stream did not send its first event'
			return
		}
	}
	started := time.new_stopwatch()
	plain := http.get('http://${address}/plain')!
	assert plain.body == 'plain'
	assert started.elapsed() < answer_limit, 'another connection was answered while the stream was open'
	handler.resume <- true
	text := read_all(mut conn)
	head := text.all_before('\r\n\r\n').to_lower_ascii()
	body := text.all_after('\r\n\r\n')
	assert head.starts_with('http/1.1 200 ok')
	assert head.contains('content-type: text/event-stream')
	assert head.contains('connection: close')
	assert !head.contains('content-length')
	assert body == 'event: first\ndata: one\n\nevent: second\ndata: two\ndata: lines\n\n'
}

const bodyless_status_codes = [100, 199, 204, 304]!

fn test_a_response_without_a_body_is_its_head_alone() {
	mut server, serving, address := start_server(StreamingHandler{})!
	defer {
		server.close()
		serving.wait()
	}
	started := time.new_stopwatch()
	head_text := request(address, 'HEAD /events HTTP/1.1\r\nHost: test\r\n\r\n')!
	assert started.elapsed() < answer_limit, 'HEAD started the stream'
	head := head_text.all_before('\r\n\r\n').to_lower_ascii()
	assert head.starts_with('http/1.1 200 ok')
	assert head.contains('content-type: text/event-stream')
	assert head.contains('connection: close')
	assert !head.contains('content-length')
	assert head_text.all_after('\r\n\r\n') == ''

	// 100 and 199 cover the whole informational class, not only 101 to 103.
	for code in bodyless_status_codes {
		text := request(address, 'GET /status/${code} HTTP/1.1\r\nHost: test\r\n\r\n')!
		status_head := text.all_before('\r\n\r\n').to_lower_ascii()
		assert status_head.starts_with('http/1.1 ${code}'), 'status ${code}'
		assert !status_head.contains('content-length'), 'status ${code}'
		assert text.all_after('\r\n\r\n') == '', 'status ${code} sent a body'
	}
}

fn test_the_server_adds_content_length_only_where_it_is_allowed() {
	mut server, serving, address := start_server(StreamingHandler{})!
	defer {
		server.close()
		serving.wait()
	}
	for code, expected in {
		200: true
		204: false
		304: false
	} {
		text := request(address, 'GET /plain-status/${code} HTTP/1.1\r\nHost: test\r\nConnection: close\r\n\r\n')!
		head := text.all_before('\r\n\r\n').to_lower_ascii()
		assert head.starts_with('http/1.1 ${code}')
		assert head.contains('content-length') == expected, 'status ${code}'
	}
}

fn test_the_server_finds_close_and_keep_alive_in_a_list_of_connection_options() {
	mut server, serving, address := start_server(StreamingHandler{})!
	defer {
		server.close()
		serving.wait()
	}
	for version, options in {
		'1.1': 'close, TE'
		'1.0': 'Keep-Alive, TE'
	} {
		text := request(address, 'GET /plain HTTP/${version}\r\nHost: test\r\nConnection: ${options}\r\n\r\n' +
			if version == '1.0' { 'GET /plain HTTP/1.0\r\nHost: test\r\n\r\n' } else { '' })!
		// Without `close` the read would only end at its timeout.
		expected := if version == '1.0' { ['keep-alive', 'close'] } else { ['close'] }
		assert text.to_lower_ascii().split('\r\n').filter(it.starts_with('connection: ')).map(it.all_after(': ')) == expected
	}
}

fn test_close_from_the_client_wins_over_keep_alive_from_the_handler() {
	mut server, serving, address := start_server(StreamingHandler{})!
	defer {
		server.close()
		serving.wait()
	}
	mut conn := net.dial_tcp(address)!
	defer { conn.close() or {} }
	conn.set_read_timeout(5 * time.second)
	conn.write_string('GET /keep-alive-upgrade HTTP/1.1\r\nHost: test\r\nConnection: close\r\n\r\n')!
	mut text := ''
	mut buffer := []u8{len: 1024}
	for {
		n := conn.read(mut buffer) or {
			assert err is io.Eof, 'the server kept the connection open: ${err}'
			break
		}
		text += buffer[..n].bytestr()
	}
	connection := text.to_lower_ascii().split('\r\n').filter(it.starts_with('connection: '))
	assert connection == ['connection: upgrade, close']
}

// A server may send interim (1xx) responses, such as `100 Continue` or
// `103 Early Hints`, before the final response to a request (RFC 9110 §15.2).
// The HTTP/1.1 client skips them and returns the final response. `101
// Switching Protocols` ends HTTP/1.1 on the connection, so it is final.

const final_response = 'HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: 5\r\nConnection: close\r\n\r\nhello'

// TCP can coalesce writes. request_receive_test.v covers exact read boundaries.
fn serve_once(mut listener net.TcpListener, parts []string) {
	defer { listener.close() or {} }
	mut conn := listener.accept() or { return }
	defer {
		conn.close() or {}
	}
	mut buf := []u8{len: 4096}
	for {
		n := conn.read(mut buf) or { return }
		if n <= 0 {
			return
		}
		if bytes.contains(buf[..n], header_terminator) {
			break
		}
	}
	for part in parts {
		conn.write_string(part) or { return }
	}
}

fn get_from(parts []string) !http.Response {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := listener.addr()!.port()!
	spawn serve_once(mut listener, parts)
	return http.get('http://127.0.0.1:${port}/')
}

fn test_early_hints_are_skipped_for_the_final_response() {
	resp := get_from(['HTTP/1.1 103 Early Hints\r\nLink: </style.css>; rel=preload\r\n\r\n' +
		final_response])!
	assert resp.status_code == 200
	assert resp.body == 'hello'
	assert resp.header.get_custom('Link') or { '' } == '', 'the interim headers leaked into the final response'
}

fn test_continue_is_skipped_for_the_final_response() {
	resp := get_from(['HTTP/1.1 100 Continue\r\n\r\n' + final_response])!
	assert resp.status_code == 200
	assert resp.body == 'hello'
}

fn test_several_interim_responses_are_skipped() {
	resp := get_from(['HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 102 Processing\r\n\r\n',
		'HTTP/1.1 103 Early Hints\r\nLink: </a.js>; rel=preload\r\n\r\n' + final_response])!
	assert resp.status_code == 200
	assert resp.body == 'hello'
}

fn test_an_interim_response_split_across_writes_is_skipped() {
	// The interim head ends mid-write, and the final status line is split.
	resp := get_from(['HTTP/1.1 103 Early', ' Hints\r\n\r\nHTT', final_response[3..]])!
	assert resp.status_code == 200
	assert resp.body == 'hello'
}

fn test_switching_protocols_is_the_final_response() {
	resp := get_from(['HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n\r\n'])!
	assert resp.status_code == 101
	assert resp.body == ''
}

// Pure unit tests for the shared `http.SSEEvent` encoder. No network involved.
fn test_sse_event_single_line_data() {
	e := http.SSEEvent{
		data: 'ping'
	}
	assert e.encode() == 'data: ping\n\n'
}

fn test_sse_event_all_fields_single_line() {
	e := http.SSEEvent{
		id:    '1'
		event: 'update'
		data:  'payload'
		retry: 3000
	}
	assert e.encode() == 'id: 1\nevent: update\ndata: payload\nretry: 3000\n\n'
}

fn test_sse_event_omits_nonpositive_retry() {
	for retry in [-1, 0] {
		e := http.SSEEvent{ data: 'ping', retry: retry }
		assert e.encode() == 'data: ping\n\n'
	}
}

fn test_sse_event_multiline_data_splits_per_line() {
	e := http.SSEEvent{
		data: 'line1\nline2\nline3'
	}
	assert e.encode() == 'data: line1\ndata: line2\ndata: line3\n\n'
}

fn test_sse_event_crlf_and_cr_are_normalized() {
	e := http.SSEEvent{
		data: 'a\r\nb\rc'
	}
	assert e.encode() == 'data: a\ndata: b\ndata: c\n\n'
}

fn test_sse_event_empty_message_is_blank_line() {
	e := http.SSEEvent{}
	assert e.encode() == '\n'
}

fn test_sse_event_id_and_event_newlines_are_stripped() {
	e := http.SSEEvent{
		id:    'a\nb'
		event: 'x\ry'
		data:  'ok'
	}
	assert e.encode() == 'id: ab\nevent: xy\ndata: ok\n\n'
}

fn test_sse_event_encode_into_reuses_one_buffer() {
	mut sb := strings.new_builder(128)
	http.SSEEvent{
		data: 'a'
	}.encode_into(mut sb)
	http.SSEEvent{
		event: 'change'
		data:  'css'
	}.encode_into(mut sb)
	assert sb.str() == 'data: a\n\nevent: change\ndata: css\n\n'
}
