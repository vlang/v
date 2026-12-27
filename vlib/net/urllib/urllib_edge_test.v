import net.urllib

// parse_request_uri is the HTTP-server entry point: it accepts absolute URIs
// and absolute paths only, and a bare `*` for OPTIONS.
fn test_parse_request_uri_accepts_request_targets() {
	u := urllib.parse_request_uri('http://example.com/a/b?q=1')!
	assert u.scheme == 'http'
	assert u.host == 'example.com'
	assert u.path == '/a/b'
	assert u.raw_query == 'q=1'

	p := urllib.parse_request_uri('/index.html')!
	assert p.path == '/index.html'

	star := urllib.parse_request_uri('*')!
	assert star.path == '*'
}

// A request target that starts with `//` is a path, not an authority: the
// request line does not carry a host there.
fn test_parse_request_uri_preserves_leading_double_slash_as_path() {
	u := urllib.parse_request_uri('//another.html')!
	assert u.host == ''
	assert u.path == '//another.html'
}

fn test_parse_request_uri_rejects_empty_and_relative_targets() {
	if u := urllib.parse_request_uri('') {
		assert false, 'empty request target parsed as ${u}'
	}
	if u := urllib.parse_request_uri('relative/path') {
		assert false, 'relative request target parsed as ${u}'
	}
}

// request_uri returns an opaque target as it is, but restores the scheme of
// one that starts with `//`, so it cannot be read back as scheme-relative.
fn test_request_uri_keeps_opaque_targets_and_their_scheme() {
	assert urllib.URL{
		opaque: 'mailto:x@y'
	}.request_uri() == 'mailto:x@y'
	assert urllib.URL{
		scheme: 'http'
		opaque: '//host/x'
	}.request_uri() == 'http://host/x'
	assert urllib.URL{
		path: '/x'
	}.request_uri() == '/x'
	assert urllib.URL{}.request_uri() == '/'
}

fn test_split_host_port_handles_brackets_and_invalid_ports() {
	h1, p1 := urllib.split_host_port('example.com:8080')
	assert h1 == 'example.com'
	assert p1 == '8080'
	h2, p2 := urllib.split_host_port('[::1]:443')
	assert h2 == '::1'
	assert p2 == '443'
	h3, p3 := urllib.split_host_port('[::1]')
	assert h3 == '::1'
	assert p3 == ''
	// An invalid port leaves the input untouched, as documented.
	h4, p4 := urllib.split_host_port('example.com:http')
	assert h4 == 'example.com:http'
	assert p4 == ''
	h5, p5 := urllib.split_host_port('example.com:')
	assert h5 == 'example.com'
	assert p5 == ''
}

fn test_url_hostname_and_port_strip_ipv6_brackets() {
	u := urllib.parse('http://[fe80::1%25eth0]:8080/x')!
	assert u.hostname() == 'fe80::1%eth0'
	assert u.port() == '8080'
	v := urllib.parse('http://[::1]/')!
	assert v.hostname() == '::1'
	assert v.port() == ''
}

// A query made only of spaces takes the no-hex fast path of escape, which
// still has to rewrite every space to `+`.
fn test_query_escape_rewrites_spaces_on_the_fast_path() {
	assert urllib.query_escape(' ') == '+'
	assert urllib.query_escape('a b') == 'a+b'
	assert urllib.path_escape('a b') == 'a%20b'
	assert urllib.query_escape('a+b') == 'a%2Bb'
}

fn test_parse_rejects_malformed_hosts() {
	for raw in ['http://[::1/', 'http://example.com:abc/', 'http://us er@example.com/',
		'http://exa\nmple.com/'] {
		if u := urllib.parse(raw) {
			assert false, '${raw} parsed as ${u}'
		}
	}
	// A colon can not start a URL: that would be a scheme without a name.
	if u := urllib.parse('://x') {
		assert false, '${u} parsed from a nameless scheme'
	}
}

fn test_parse_rejects_control_characters_and_bad_path_escapes() {
	if u := urllib.parse('http://example.com/a\rb') {
		assert false, 'control character parsed: ${u}'
	}
	if u := urllib.parse('http://example.com/%zz') {
		assert false, 'bad escape parsed: ${u}'
	}
}

fn test_is_abs_and_parsing_a_reference_against_a_base() {
	base := urllib.parse('http://a/b/c')!
	assert base.is_abs()
	assert !urllib.parse('/x')!.is_abs()
	// URL.parse is the method form of parse + resolve_reference.
	assert base.parse('../d')!.str() == 'http://a/d'
}

fn test_resolve_reference_with_an_opaque_reference() {
	base := urllib.parse('http://a/b/c')!
	resolved := base.resolve_reference(urllib.parse('mailto:x@y')!)!
	assert resolved.str() == 'mailto:x@y'
}

// query() is the silent variant of parse_query: a malformed escape is
// dropped there, but reported by parse_query.
fn test_query_is_silent_where_parse_query_errors() {
	u := urllib.parse('http://example.com/?a=%')!
	assert u.query().len == 0
	if _ := urllib.parse_query('a=%') {
		assert false, 'parse_query must report the malformed escape'
	}
}

fn test_parse_query_splits_on_semicolons_and_skips_empty_pairs() {
	v := urllib.parse_query('a=1;b=2&&c')!
	assert v.get('a')? == '1'
	assert v.get('b')? == '2'
	assert v.get('c')? == ''
	assert v.len == 3
}

fn test_values_encode_omits_the_equals_sign_for_empty_values() {
	mut v := urllib.new_values()
	v.add('a', '')
	v.add('b', 'x y')
	assert v.encode() == 'a&b=x+y'
}

fn test_valid_userinfo_accepts_rfc3986_chars_and_rejects_others() {
	for s in ['user', 'u:ser', 'a-b._~', "!$&'()*+,;=", 'p%40', '@'] {
		assert urllib.valid_userinfo(s), s
	}
	for s in ['u ser', 'u/ser', 'u?ser', 'u#ser'] {
		assert !urllib.valid_userinfo(s), s
	}
}

fn test_resolve_pathless_reference_against_opaque_base() {
	base := urllib.parse('mailto:me@example.org?subject=one')!
	assert base.parse('#x')!.str() == 'mailto:me@example.org?subject=one#x'
	assert base.parse('?subject=two')!.str() == 'mailto:me@example.org?subject=two'
	assert base.parse('?')!.str() == 'mailto:me@example.org?'
	assert base.parse('')!.str() == base.str()
	assert base.parse('/other')!.opaque == ''
}
