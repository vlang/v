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
