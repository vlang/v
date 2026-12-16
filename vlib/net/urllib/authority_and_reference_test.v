import net.urllib { join_host_port, split_host_port }

fn resolve(base string, ref string) string {
	b := urllib.parse(base) or { panic(err) }
	r := urllib.parse(ref) or { panic(err) }
	return b.resolve_reference(&r) or { panic(err) }.str()
}

// RFC 3986 section 5.4: reference resolution examples.
fn test_rfc3986_examples() {
	base := 'http://a/b/c/d;p?q'
	examples := {
		'g:h':           'g:h'
		'g':             'http://a/b/c/g'
		'./g':           'http://a/b/c/g'
		'g/':            'http://a/b/c/g/'
		'/g':            'http://a/g'
		'//g':           'http://g'
		'?y':            'http://a/b/c/d;p?y'
		'g?y':           'http://a/b/c/g?y'
		'#s':            'http://a/b/c/d;p?q#s'
		'g#s':           'http://a/b/c/g#s'
		'g?y#s':         'http://a/b/c/g?y#s'
		';x':            'http://a/b/c/;x'
		'g;x':           'http://a/b/c/g;x'
		'g;x?y#s':       'http://a/b/c/g;x?y#s'
		'':              'http://a/b/c/d;p?q'
		'.':             'http://a/b/c/'
		'./':            'http://a/b/c/'
		'..':            'http://a/b/'
		'../':           'http://a/b/'
		'../g':          'http://a/b/g'
		'../..':         'http://a/'
		'../../':        'http://a/'
		'../../g':       'http://a/g'
		'../../../g':    'http://a/g'
		'../../../../g': 'http://a/g'
		'/./g':          'http://a/g'
		'/../g':         'http://a/g'
		'g.':            'http://a/b/c/g.'
		'.g':            'http://a/b/c/.g'
		'g..':           'http://a/b/c/g..'
		'..g':           'http://a/b/c/..g'
		'./../g':        'http://a/b/g'
		'./g/.':         'http://a/b/c/g/'
		'g/./h':         'http://a/b/c/g/h'
		'g/../h':        'http://a/b/c/h'
		'g;x=1/./y':     'http://a/b/c/g;x=1/y'
		'g;x=1/../y':    'http://a/b/c/y'
	}
	for ref, expected in examples {
		assert resolve(base, ref) == expected, 'ref `${ref}`'
	}
}

// A reference with an empty query (`?`) defines the query, so the base query is dropped.
fn test_empty_query_reference_replaces_the_base_query() {
	assert resolve('http://a/b/c/d;p?q', '?') == 'http://a/b/c/d;p?'
	assert resolve('http://a/b/c/d;p?q#f', '?#s') == 'http://a/b/c/d;p?#s'
}

fn test_inherit_explicitly_empty_query() {
	assert resolve('http://a/b?', '#s') == 'http://a/b?#s'
	assert resolve('http://a/b?', '') == 'http://a/b?'
	assert resolve('http://a/b?', 'c') == 'http://a/c'
}

// Empty path segments are part of the path (RFC 3986 section 5.2.4), also at its start.
fn test_resolve_reference_keeps_leading_empty_path_segments() {
	assert resolve('http://x/', 'http://h//x') == 'http://h//x'
	assert resolve('http://x/', 'https://cdn.example//img//a.png') == 'https://cdn.example//img//a.png'
	assert resolve('http://a/', './/a') == 'http://a//a'
	assert resolve('http://a/b/', '/.//') == 'http://a//'
	assert resolve('http://h//p/', 'q') == 'http://h//p/q'
}

fn test_resolve_reference_still_adds_a_single_leading_slash() {
	assert resolve('http://a', 'g') == 'http://a/g'
	assert resolve('http://a/b/c', '../../../g') == 'http://a/g'
	assert resolve('http://a/b/c', '/../g') == 'http://a/g'
}

fn test_empty_segments_after_root_or_parent_reference() {
	assert resolve('http://a/', '/..//g') == 'http://a//g'
	assert resolve('http://a/b/', '../..//g') == 'http://a//g'
	assert resolve('http://a', './/g') == 'http://a//g'
}

// RFC 3986 allows a %-escape in the host only for a non-ASCII byte,
// except `%25` in an IPv6 zone identifier (RFC 6874).
fn test_parse_rejects_ascii_escape_anywhere_in_host() {
	for s in ['http://a%2F', 'http://%2Fa', 'http://a%2Fb/c', 'http://ex%41mple.com/', '//%2fa',
		'http://u@%00a/'] {
		if u := urllib.parse(s) {
			assert false, '${s} should not parse, got host ${u.host}'
		}
	}
}

fn test_parse_keeps_valid_host_escapes() {
	assert urllib.parse('http://%C3%A9.com/')!.host == 'é.com'
	assert urllib.parse('http://[fe80::1%25en0]/')!.host == '[fe80::1%en0]'
	assert urllib.parse('http://[fe80::1%25en0]:8080/')!.host == '[fe80::1%en0]:8080'
	assert urllib.parse('http://example.com/')!.host == 'example.com'
}

fn test_parse_preserves_explicit_empty_password() {
	urls := {
		'http://user:@example.com/':        'user'
		'http://:@example.com/':            ''
		'http://user%3Aname:@example.com/': 'user:name'
		'http://%3A:@example.com/':         ':'
	}
	for input, username in urls {
		url := urllib.parse(input)!
		userinfo := url.user or { panic('expected userinfo') }
		assert userinfo.username == username
		assert userinfo.password == ''
		assert userinfo.password_set
		assert url.str() == input
		roundtrip := urllib.parse(url.str())!
		roundtrip_user := roundtrip.user or { panic('expected userinfo after round trip') }
		assert roundtrip_user.username == username
		assert roundtrip_user.password == ''
		assert roundtrip_user.password_set
	}
}

fn test_parse_encoded_colon_username_without_password() {
	urls := {
		'http://user@example.com/':        'user'
		'http://user%3Aname@example.com/': 'user:name'
		'http://%3A@example.com/':         ':'
	}
	for input, username in urls {
		url := urllib.parse(input)!
		userinfo := url.user or { panic('expected userinfo') }
		assert userinfo.username == username
		assert userinfo.password == ''
		assert !userinfo.password_set
		assert url.str() == input
	}
}

fn test_parse_password_uses_first_literal_colon() {
	urls := {
		'http://:password@example.com/':        ['', 'password', 'http://:password@example.com/']
		'http://user:pass%3Aword@example.com/': ['user', 'pass:word',
			'http://user:pass%3Aword@example.com/']
		'http://user:a:b@example.com/':         ['user', 'a:b', 'http://user:a%3Ab@example.com/']
		'http://user::@example.com/':           ['user', ':', 'http://user:%3A@example.com/']
	}
	for input, expected in urls {
		url := urllib.parse(input)!
		userinfo := url.user or { panic('expected userinfo') }
		assert userinfo.username == expected[0]
		assert userinfo.password == expected[1]
		assert userinfo.password_set
		assert url.str() == expected[2]
	}
}

fn test_resolve_reference_preserves_explicit_empty_credentials() {
	base := urllib.parse('http://:@example.com/base')!
	resolved := base.resolve_reference(urllib.parse('next')!)!
	assert resolved.str() == 'http://:@example.com/next'
	userinfo := resolved.user or { panic('expected userinfo') }
	assert userinfo.username == ''
	assert userinfo.password == ''
	assert userinfo.password_set
}

fn test_join_host_port() {
	assert join_host_port('localhost', '8080') == 'localhost:8080'
	assert join_host_port('::1', '80') == '[::1]:80'
	assert join_host_port('example.com', '') == 'example.com:'
}

fn test_join_host_port_empty_components() {
	assert join_host_port('', '') == ':'
	assert join_host_port('', '8080') == ':8080'
	assert join_host_port('::1', '') == '[::1]:'
}

fn test_join_host_port_ipv6_and_zone() {
	assert join_host_port('2001:db8::1', '443') == '[2001:db8::1]:443'
	assert join_host_port('::ffff:192.0.2.1', '80') == '[::ffff:192.0.2.1]:80'
	assert join_host_port('fe80::1%ETH0', '0') == '[fe80::1%ETH0]:0'
}

fn test_join_host_port_accepts_bracketed_ipv6() {
	assert join_host_port('[::1]', '80') == '[::1]:80'
	assert join_host_port('[fe80::1%eth0]', '') == '[fe80::1%eth0]:'
}

fn test_join_host_port_round_trip() {
	for host in ['', 'example.com', '127.0.0.1', '::1', 'fe80::1%eth0'] {
		for port in ['', '0', '443', '65535'] {
			got_host, got_port := split_host_port(join_host_port(host, port))
			assert got_host == host
			assert got_port == port
		}
	}
}

fn test_join_host_port_preserves_host_and_service_spelling() {
	assert join_host_port('Example.COM', 'http') == 'Example.COM:http'
	assert join_host_port('::1', 'https') == '[::1]:https'
}
