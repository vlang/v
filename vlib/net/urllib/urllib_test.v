// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
import net.urllib { Values, join_host_port, split_host_port }

fn test_str() {
	url := urllib.parse('https://en.wikipedia.org/wiki/Brazil_(1985_film)') or {
		panic('unable to parse URL')
	}
	assert url.str() == 'https://en.wikipedia.org/wiki/Brazil_(1985_film)'
}

fn test_escape_unescape() {
	mut original := 'те ст: т\\%'
	mut escaped := urllib.query_escape(original)
	assert escaped == '%D1%82%D0%B5+%D1%81%D1%82%3A+%D1%82%5C%25'
	mut unescaped := urllib.query_unescape(escaped)!
	assert unescaped == original

	original = 'Hellö Wörld@vlang'
	escaped = urllib.query_escape(original)
	assert escaped == 'Hell%C3%B6+W%C3%B6rld%40vlang'
	unescaped = urllib.query_unescape(escaped)!
	assert unescaped == original
}

const test_malformed_query_escapes = ['%', '%zz', '%4', '%A', '%2z', '%C3%A', '%%z', 'trailing%2',
	'%l', '%t', '%c', '%c+']!

fn test_query_unescape_rejects_malformed_escapes() {
	for input in test_malformed_query_escapes {
		if result := urllib.query_unescape(input) {
			_ = result
			assert false, 'query_unescape accepted malformed escape ${input}'
		} else {
			assert err.msg().contains('invalid URL escape')
		}
		if result := urllib.path_unescape(input) {
			_ = result
			assert false, 'path_unescape accepted malformed escape ${input}'
		} else {
			assert err.msg().contains('invalid URL escape')
		}
	}
}

fn test_query_unescape_keeps_valid_escape_semantics() {
	assert urllib.query_unescape('%25')! == '%'
	assert urllib.query_unescape('%2541')! == '%41'
	assert urllib.query_unescape('%C3%A9')! == 'é'
	assert urllib.query_unescape('a+b')! == 'a b'
	assert urllib.path_unescape('a+b')! == 'a+b'
}

fn test_parse_query() {
	q1 := urllib.parse_query('format=%22%25l%3A+%25c+%25t%22')!
	q2 := urllib.parse_query('format="%l:+%c+%t"')!
	// dump(q1)
	// dump(q2)
	assert q1.get('format')? == '"%l: %c %t"'
	assert q2.get('format')? == '"%l: %c %t"'
}

fn test_parse_query_preserves_literal_percent_markers() {
	query := urllib.parse_query('%zz=%l+%c+%t&%l=%t&chain=%z%z&letter=%cZ&short=%c&valid=%cA')!
	assert query.get('%zz')? == '%l %c %t'
	assert query.get('%l')? == '%t'
	assert query.get('chain')? == '%z%z'
	assert query.get('letter')? == '%cZ'
	assert query.get('short')? == '%c'
	assert query.get('valid')? == urllib.query_unescape('%cA')!
}

const test_incomplete_hex_escapes = ['%', '%4', '%A', '%4l', '%2z', '%C3%A', '%d', '%e', '%%z',
	'%%%z', '%%%%z', '%c%']!

fn test_parse_query_rejects_incomplete_hex_escapes() {
	for input in test_incomplete_hex_escapes {
		if values := urllib.parse_query('key=${input}') {
			_ = values
			assert false, 'parse_query accepted malformed escape ${input}'
		} else {
			assert err.msg().contains('failed parsing query string')
		}
	}
	if values := urllib.parse_query('%C3%A=value') {
		_ = values
		assert false, 'parse_query accepted a malformed escape in the key'
	} else {
		assert err.msg().contains('failed parsing query string')
	}
}

fn test_parse_query_orders() {
	query_one :=
		urllib.parse_query('https://someapi.com/endpoint?gamma=zalibaba&tau=1&alpha=alibaba&signature=alibaba123')!
	qvalues := query_one.values()
	assert qvalues == ['zalibaba', '1', 'alibaba', 'alibaba123']
}

fn test_parse_missing_host() {
	// issue #10311: serializing a scheme-only URL (no host) must not crash.
	// `http:///` round-trips exactly: it used to emit `http://///`, each
	// parse → str cycle growing the path by two slashes (the authority
	// separator was swallowed into the path).
	url := urllib.parse('http:///')!
	assert url.path == '/'
	assert url.str() == 'http:///'
	assert urllib.parse(url.str())!.str() == 'http:///'
}

// testing the case where the key as a null value
// e.g ?key=
fn test_parse_none_value() {
	query_one := urllib.parse_query('gamma=zalibaba&tau=1&alpha=alibaba&signature=')!
	qvalues := query_one.values()
	qvalues_map := query_one.to_map()
	assert qvalues == ['zalibaba', '1', 'alibaba']
	assert qvalues_map == {
		'gamma':     ['zalibaba']
		'tau':       ['1']
		'alpha':     ['alibaba']
		'signature': ['']
	}
}

// testing the case where the query as empity value
// e.g https://www.vlang.dev?alibaba
fn test_parse_empty_query_one() {
	query_str := 'alibaba'
	query_one := urllib.parse_query(query_str)!
	qvalues := query_one.values()
	qvalues_map := query_one.to_map()
	query_encode := query_one.encode()
	assert qvalues == []
	assert qvalues_map == {
		'alibaba': ['']
	}
	assert query_str == query_encode
}

// testing the case where the query as empty value
// e.g https://www.vlang.dev?
fn test_parse_empty_query_two() {
	query_str := ''
	query_one := urllib.parse_query(query_str)!
	qvalues := query_one.values()
	qvalues_map := query_one.to_map()
	query_encode := query_one.encode()
	assert qvalues == []
	assert qvalues_map == {}
	assert query_str == query_encode
}

// testing the case where the URL ends with '?' and its query holds another '?'
fn test_parse_query_with_extra_question_mark() {
	// a single trailing '?' means: an empty query, that should still be printed
	u := urllib.parse('http://example.com/p?')!
	assert u.path == '/p'
	assert u.raw_query == ''
	assert u.force_query == true
	assert u.str() == 'http://example.com/p?'
	// the query holds a '?' of its own, so it is not empty and no force is needed
	v := urllib.parse('http://example.com/p?a=1?')!
	assert v.path == '/p'
	assert v.raw_query == 'a=1?'
	assert v.force_query == false
	assert v.str() == 'http://example.com/p?a=1?'
	// a '?' in the middle does not end the URL, it is part of the query
	w := urllib.parse('http://example.com/p?a=1?b=2')!
	assert w.path == '/p'
	assert w.raw_query == 'a=1?b=2'
	assert w.force_query == false
	assert w.str() == 'http://example.com/p?a=1?b=2'
	// normal, single '?' URLs are not affected
	x := urllib.parse('http://example.com/p?a=1&b=2')!
	assert x.path == '/p'
	assert x.raw_query == 'a=1&b=2'
	assert x.force_query == false
	assert x.str() == 'http://example.com/p?a=1&b=2'
	assert urllib.parse('http://example.com/p')!.str() == 'http://example.com/p'
}

const test_parse_urls = [
	'jdbc:mysql://test_user:ouupppssss@localhost:3306/sakila?profileSQL=true',
	'ftp://ftp.is.co.za/rfc/rfc1808.txt',
	'http://www.ietf.org/rfc/rfc2396.txt#header1',
	'ldap://[2001:db8::7]/c=GB?objectClass=one&objectClass=two',
	'mailto:John.Doe@example.com',
	'news:comp.infosystems.www.servers.unix',
	'tel:+1-816-555-1212',
	'telnet://192.0.2.16:80/',
	'urn:oasis:names:specification:docbook:dtd:xml:4.1.2',
	'foo://example.com:8042/over/there?name=ferret#nose',
	'ftp://2001:0db8:85a3:0000:0000:8a2e:0370:7334/path/file.txt',
	'ws://[2001:0db8:85a3:0000:0000:8a2e:0370:7334]:4000',
	'/2000k/hls/mixed.m3u8',
	'2000k/hls/mixed.m3u8',
	'./2000k:hls/mixed.m3u8',
]!

fn test_parse() {
	for url in test_parse_urls {
		urllib.parse(url)!
	}

	test_url := 'https://joe:pass@www.mydomain.com:8080/som/url?param1=test1&param2=test2&foo=bar#testfragment'
	u := urllib.parse(test_url)!
	if user := u.user {
		assert u.scheme == 'https' && u.hostname() == 'www.mydomain.com' && u.port() == '8080'
			&& u.path == '/som/url' && u.fragment == 'testfragment' && user.username == 'joe'
			&& user.password == 'pass'
	}

	v :=
		urllib.parse('https://vip.ffzy-online4.com/20230205/6094_d2720761/index.m3u8')!.resolve_reference(urllib.parse('2000k/hls/mixed.m3u8')!)!
	assert v.str() == 'https://vip.ffzy-online4.com/20230205/6094_d2720761/2000k/hls/mixed.m3u8'
}

fn test_parse_authority() {
	test_urls := {
		'ftp://webmaster@www.google.com/':            ['webmaster', '']
		'http://j@ne:password@google.com':            ['j@ne', 'password']
		'http://jane:p@ssword@google.com/p@th?q=@go': ['jane', 'p@ssword']
	}

	for url, expected in test_urls {
		u := urllib.parse(url)!
		if user := u.user {
			assert user.username == expected[0]
			assert user.password == expected[1]
		}
	}
}

fn test_parse_rejects_backslash_in_authority() {
	invalid_urls := [
		r'http://127.0.0.1\@google.com/',
		r'http://user@google.com\path',
		r'http://google.com\path',
	]
	for url in invalid_urls {
		if _ := urllib.parse(url) {
			assert false, 'parser must reject "${url}"'
		}
	}
}

const test_valid_zone_escapes = ['eth%20', 'eth%25', '%20', '%25']!
const test_invalid_zone_escapes = ['eth%ff', 'eth%2F', 'eth%00', 'eth%', 'eth%2', 'eth%GG']!

// test_parse_rejects_invalid_zone_escape checks that an invalid %-escape in
// an IPv6 zone identifier is rejected, like Go does, instead of being
// silently accepted.
// See https://github.com/vlang/v/issues/30147
fn test_parse_rejects_invalid_zone_escape() {
	// Go: parse "http://[fe80::1%25%ff00]/": invalid URL escape "%ff"
	if _ := urllib.parse('http://[fe80::1%25%ff00]/') {
		assert false, 'parser must reject an invalid zone escape'
	}
	// a valid zone identifier still parses
	u := urllib.parse('http://[fe80::1%25eth0]/') or {
		assert false, 'parser must accept a valid zone identifier: ${err}'
		return
	}
	assert u.hostname() == 'fe80::1%eth0'
	for zone in test_valid_zone_escapes {
		url := urllib.parse('http://[fe80::1%25${zone}]/')!
		expected := zone.replace('%20', ' ').replace('%25', '%')
		assert url.hostname() == 'fe80::1%${expected}'
	}
	for zone in test_invalid_zone_escapes {
		if _ := urllib.parse('http://[fe80::1%25${zone}]/') {
			assert false, 'accepted invalid zone escape ${zone}'
		}
	}
}

fn test_parse_allows_apostrophe_in_authority() {
	url := urllib.parse("http://o'connor@example'host/")!
	assert url.host == "example'host"
	if user := url.user {
		assert user.username == "o'connor"
	}
}

fn test_parse_slashes() {
	assert urllib.parse('/')!.str() == '/'
	assert urllib.parse('//')!.str() == '//'
	assert urllib.parse('///')!.str() == '///'
}

fn test_parse_scheme_with_empty_authority() {
	// The `//` after the scheme is an empty authority, not part of the path.
	for s, want in {
		'http://':   'http:'
		'file://':   'file:'
		'http://?q': 'http:?q'
		'http://?':  'http:?'
		'http://#f': 'http:#f'
	} {
		u := urllib.parse(s)!
		assert u.host == '', s
		assert u.path == '', s
		assert u.str() == want, s
	}
	assert urllib.parse('http:///p')!.path == '/p'
}

const test_backslash_paths = [r'http://example.com/\/x', r'http://example.com/%5c/\/x']!

fn test_path_backslash_is_escaped_on_output() {
	for input in test_backslash_paths {
		u := urllib.parse(input)!
		assert u.path.contains(r'\')
		assert !u.escaped_path().contains(r'\')
		assert !u.str().contains(r'\')
		assert !u.request_uri().contains(r'\')
		assert urllib.parse(u.str())!.path == u.path
	}
	u := urllib.parse(r'http://example.com/\/x')!
	assert u.str() == 'http://example.com/%5C/x'
	assert u.request_uri() == '/%5C/x'
	encoded := urllib.parse('http://example.com/%5c/x')!
	assert encoded.str() == 'http://example.com/%5c/x'
	assert encoded.escaped_path() == '/%5c/x'
	quoted := urllib.parse("http://example.com/a'b")!
	assert quoted.str() == "http://example.com/a'b"
}

fn test_escaped_path_requires_raw_path_to_decode_to_path() {
	// raw_path is only trusted when it decodes back to path, like Go's EscapedPath.
	u := urllib.URL{
		path:     '/foo'
		raw_path: '/bar'
	}
	assert u.escaped_path() == '/foo'
	assert urllib.URL{
		path:     '/foo/bar'
		raw_path: '/foo%2fbar'
	}.escaped_path() == '/foo%2fbar'
	assert urllib.URL{
		path:     '/a b'
		raw_path: '/a%zz'
	}.escaped_path() == '/a%20b'
}

const test_query_round_trips = ['', '?', '??', '?a=1?', 'mailto:user@example.com?a=1?',
	'/p?a=1?#fragment?']!

fn test_parse_empty_and_question_only_relative_urls() ! {
	for raw in test_query_round_trips {
		u := urllib.parse(raw)!
		assert u.str() == raw
	}
	u := urllib.parse('?')!
	assert u.raw_query == ''
	assert u.force_query
	v := urllib.parse('??')!
	assert v.raw_query == '?'
	assert !v.force_query
	w := urllib.parse('/p?a=1?#fragment?')!
	assert w.raw_query == 'a=1?'
	assert w.fragment == 'fragment?'
}

// A URL with a scheme and an empty authority (`file:///c:/x/y`, `http:///x`)
// must not swallow the authority separator into the path, or `parse` → `str`
// round trips grow by two slashes each cycle:
// `file:///c:/x/y` used to become `file://///c:/x/y`.
fn test_parse_str_round_trip_scheme_with_empty_authority() {
	u := urllib.parse('file:///c:/x/y')!
	assert u.path == '/c:/x/y'
	assert u.str() == 'file:///c:/x/y'
	v := urllib.parse('http:///x')!
	assert v.path == '/x'
	assert v.str() == 'http:///x'
	// scheme-less relative references still keep `///` in their path:
	assert urllib.parse('///')!.str() == '///'
	// re-serialization must be stable:
	assert urllib.parse(u.str())!.str() == 'file:///c:/x/y'
	assert urllib.parse(v.str())!.str() == 'http:///x'
}

fn test_add_and_get_key_val() {
	mut values := Values{}
	values.add('key', 'value')
	present_val := values.get('key') or { '' }
	absent_val := values.get('key1') or { '' }
	assert present_val == 'value'
	assert absent_val == ''
}

fn test_get_all_with_key() {
	mut values := Values{}
	values.add('key', 'value1')
	values.add('key', 'value2')
	key_values := values.get_all('key')
	assert key_values == ['value1', 'value2']
}

fn test_set_with_key() {
	mut values := Values{}
	values.add('key', 'value1')
	values.add('key', 'value2')
	values.add('key1', 'value2')
	values.set('key1', 'vlang')
	key_values := values.get_all('key')
	key2_values := values.get_all('key1')
	assert key_values == ['value1', 'value2']
	assert key2_values == ['vlang']
}

fn test_set_missing_key() {
	mut values := Values{}
	values.set('err', 'err1')
	vals := values.get_all('err')
	assert vals == ['err1']
}

fn test_del_removes_every_value_of_the_key() {
	mut values := Values{}
	values.add('key', 'value1')
	values.add('key', 'value2')
	values.add('other', 'value3')
	values.add('key', 'value4')
	values.del('key')
	assert values.get_all('key') == []
	assert values.get_all('other') == ['value3']
	assert values.len == 1
	assert values.encode() == 'other=value3'
}

fn test_set_replaces_all_values_of_a_repeated_key_with_one() {
	mut values := urllib.parse_query('a=1&b=2&a=3')!
	values.set('a', 'x')
	assert values.get_all('a') == ['x']
	assert values.get_all('b') == ['2']
	assert values.len == 2
	assert values.encode() == 'a=x&b=2'
}

fn test_set_keeps_the_position_of_the_first_value() {
	mut values := urllib.new_values()
	values.add('b', '1')
	values.add('a', '2')
	values.add('b', '3')
	values.add('c', '4')
	values.set('b', 'y')
	assert values.encode() == 'b=y&a=2&c=4'
}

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

const test_escaped_ascii_hosts = ['http://a%2F', 'http://%2Fa', 'http://a%2Fb/c',
	'http://ex%41mple.com/', '//%2fa', 'http://u@%00a/']!

// RFC 3986 allows a %-escape in the host only for a non-ASCII byte,
// except `%25` in an IPv6 zone identifier (RFC 6874).
fn test_parse_rejects_ascii_escape_anywhere_in_host() {
	for s in test_escaped_ascii_hosts {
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

const test_round_trip_hosts = ['', 'example.com', '127.0.0.1', '::1', 'fe80::1%eth0']!
const test_round_trip_ports = ['', '0', '443', '65535']!

fn test_join_host_port_round_trip() {
	for host in test_round_trip_hosts {
		for port in test_round_trip_ports {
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

fn test_fragment_escapes_are_kept() {
	// Escapes in the fragment must survive parse -> str, like Go's net/url.
	u := urllib.parse('https://example.com/cb#title=a%26b&state=1')!
	assert u.fragment == 'title=a&b&state=1'
	assert u.raw_fragment == 'title=a%26b&state=1'
	assert u.str() == 'https://example.com/cb#title=a%26b&state=1'

	v := urllib.parse('https://example.com/#/files/a%2Fb.txt')!
	assert v.fragment == '/files/a/b.txt'
	assert v.raw_fragment == '/files/a%2Fb.txt'
	assert v.str() == 'https://example.com/#/files/a%2Fb.txt'

	w := urllib.parse('https://example.com/cb#title=a%3Db')!
	assert w.str() == 'https://example.com/cb#title=a%3Db'
}

fn test_escaped_fragment_requires_raw_fragment_to_decode_to_fragment() {
	assert urllib.URL{
		fragment:     'a/b'
		raw_fragment: 'a%2Fb'
	}.escaped_fragment() == 'a%2Fb'
	assert urllib.URL{
		fragment:     'a/b'
		raw_fragment: 'a%b'
	}.escaped_fragment() == 'a/b'
	assert urllib.URL{
		fragment:     'a b'
		raw_fragment: 'a%zz'
	}.escaped_fragment() == 'a%20b'
	// a fragment containing characters that need escaping is escaped on output
	assert urllib.parse('https://example.com/#a b')!.str() == 'https://example.com/#a%20b'
}

fn test_resolve_reference_keeps_raw_fragment() {
	base := urllib.parse('http://a/b/c/d;p?q#title=a%26b')!
	assert base.parse('')!.str() == 'http://a/b/c/d;p?q#title=a%26b'
	assert base.parse('#x')!.str() == 'http://a/b/c/d;p?q#x'
}

fn test_fragment_round_trips() {
	for url in ["https://example.com/#it's", 'https://example.com/#x%3Fy', '#%C3%A9'] {
		assert urllib.parse(url)!.str() == url
	}
	base := urllib.parse('https://example.com/a')!
	assert base.parse('b#a%26b')!.parse('')!.str() == 'https://example.com/b#a%26b'
}

fn test_assigning_fragment_ignores_stale_raw_fragment() {
	mut u := urllib.parse('https://example.com/#a%26b')!
	assert u.fragment == 'a&b'
	assert u.escaped_fragment() == 'a%26b'
	// raw_fragment still holds the parsed escapes, but no longer decodes to fragment.
	u.fragment = 'c d'
	assert u.escaped_fragment() == 'c%20d'
	assert u.str() == 'https://example.com/#c%20d'
}
