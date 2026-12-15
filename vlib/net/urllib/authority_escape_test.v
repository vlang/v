import net.urllib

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
