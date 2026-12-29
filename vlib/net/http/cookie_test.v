import net.http
import time

struct SetCookieTestCase {
	cookie &http.Cookie
	raw    string
}

struct ReadSetCookiesTestCase {
	header  map[string][]string
	cookies []&http.Cookie
}

struct AddCookieTestCase {
	cookie []&http.Cookie
	raw    string
}

const write_set_cookie_tests = [
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:  'cookie-1'
			value: 'v1'
		}
		raw:    'cookie-1=v1'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:    'cookie-2'
			value:   'two'
			max_age: 3600
		}
		raw:    'cookie-2=two; Max-Age=3600'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:   'cookie-3'
			value:  'three'
			domain: '.example.com'
		}
		raw:    'cookie-3=three; Domain=example.com'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:  'cookie-4'
			value: 'four'
			path:  '/restricted/'
		}
		raw:    'cookie-4=four; Path=/restricted/'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:   'cookie-5'
			value:  'five'
			domain: 'wrong;bad.abc'
		}
		raw:    'cookie-5=five'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:   'cookie-6'
			value:  'six'
			domain: 'bad-.abc'
		}
		raw:    'cookie-6=six'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:   'cookie-7'
			value:  'seven'
			domain: '127.0.0.1'
		}
		raw:    'cookie-7=seven; Domain=127.0.0.1'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:   'cookie-7b'
			value:  'seven'
			domain: '256.0.0.1'
		}
		raw:    'cookie-7b=seven'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:   'cookie-8'
			value:  'eight'
			domain: '::1'
		}
		raw:    'cookie-8=eight'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:    'cookie-9'
			value:   'expiring'
			expires: time.unix(1257894000)
		}
		raw:    'cookie-9=expiring; Expires=Tue, 10 Nov 2009 23:00:00 GMT'
	},
	// According to IETF 6265 Section 5.1.1.5, the year cannot be less than 1601
	// SetCookieTestCase{
	// 	cookie: &http.Cookie{name: 'cookie-10', value: 'expiring-1601', expires: time.parse('Mon, 01 Jan 1601 01:01:01 GMT')},
	// 	raw: 'cookie-10=expiring-1601; Expires=Mon, 01 Jan 1601 01:01:01 GMT'
	// },
	// SetCookieTestCase{
	// 	cookie: &http.Cookie{name: 'cookie-11', value: 'invalid-expiry', expires: time.parse('Mon, 01 Jan 1600 01:01:01 GMT')},
	// 	raw: 'cookie-11=invalid-expiry'
	// },
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:      'cookie-12'
			value:     'samesite-default'
			same_site: .same_site_default_mode
		}
		raw:    'cookie-12=samesite-default'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:      'cookie-13'
			value:     'samesite-lax'
			same_site: .same_site_lax_mode
		}
		raw:    'cookie-13=samesite-lax; SameSite=Lax'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:      'cookie-14'
			value:     'samesite-strict'
			same_site: .same_site_strict_mode
		}
		raw:    'cookie-14=samesite-strict; SameSite=Strict'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:      'cookie-15'
			value:     'samesite-none'
			same_site: .same_site_none_mode
		}
		raw:    'cookie-15=samesite-none; SameSite=None'
	},
	// The 'special' cookies have values containing commas or spaces which
	// are disallowed by RFC 6265 but are common in the wild.
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:  'special-1'
			value: 'a z'
		}
		raw:    'special-1="a z"'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:  'special-2'
			value: ' z'
		}
		raw:    'special-2=" z"'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:  'special-3'
			value: 'a '
		}
		raw:    'special-3="a "'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:  'special-4'
			value: ' '
		}
		raw:    'special-4=" "'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:  'special-5'
			value: 'a,z'
		}
		raw:    'special-5="a,z"'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:  'special-6'
			value: ',z'
		}
		raw:    'special-6=",z"'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:  'special-7'
			value: 'a,'
		}
		raw:    'special-7="a,"'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:  'special-8'
			value: ','
		}
		raw:    'special-8=","'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:  'empty-value'
			value: ''
		}
		raw:    'empty-value='
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name: ''
		}
		raw:    ''
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name: '\t'
		}
		raw:    ''
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name: '\r'
		}
		raw:    ''
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:  'a\nb'
			value: 'v'
		}
		raw:    ''
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:  'a\nb'
			value: 'v'
		}
		raw:    ''
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:  'a\rb'
			value: 'v'
		}
		raw:    ''
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:  'complex-value'
			value: 'a b,c;d'
		}
		raw:    'complex-value="a b,cd"'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:  'invalid-bytes'
			value: ' a"b\\c;'
		}
		raw:    'invalid-bytes=" abc"'
	},
	SetCookieTestCase{
		cookie: &http.Cookie{
			name:  'only-invalid'
			value: '";'
		}
		raw:    'only-invalid='
	},
]
const add_cookies_tests = [
	AddCookieTestCase{
		cookie: []
		raw:    ''
	},
	AddCookieTestCase{
		cookie: [&http.Cookie{
			name:  'cookie-1'
			value: 'v1'
		}]
		raw:    'cookie-1=v1'
	},
	AddCookieTestCase{
		cookie: [&http.Cookie{
			name:  'cookie-1'
			value: 'v1'
		}, &http.Cookie{
			name:  'cookie-2'
			value: 'v2'
		}, &http.Cookie{
			name:  'cookie-3'
			value: 'v3'
		}]
		raw:    'cookie-1=v1; cookie-2=v2; cookie-3=v3'
	},
]

fn test_write_set_cookies() {
	for _, tt in write_set_cookie_tests {
		assert tt.cookie.str() == tt.raw
	}
}

fn test_sanitize_cookie_value_filters_bytes_and_preserves_edge_quoting() {
	assert http.sanitize_cookie_value('') == ''
	assert http.sanitize_cookie_value('\x00a\tb\r\nc\x7f"\\;') == 'abc'
	assert http.sanitize_cookie_value([u8(0), u8(0x7f), u8(0xff)].bytestr()) == ''
	assert http.sanitize_cookie_value('a b,c') == '"a b,c"'
	assert http.sanitize_cookie_value('; a') == '" a"'
	assert http.sanitize_cookie_value('a ;') == '"a "'
	assert http.sanitize_cookie_value(';,a') == '",a"'
	assert http.sanitize_cookie_value('a,;') == '"a,"'
}

const valid_ipv4_domains = ['0.0.0.0', '127.0.0.1', '255.255.255.255']!
const invalid_ipv4_domains = ['256.0.0.1', '127.0.0', '127.0.0.1.2', '1..2.3', '-1.2.3.4', '1234.1.1.1']!

fn test_cookie_ipv4_domain_boundaries() {
	for domain in valid_ipv4_domains {
		cookie := http.Cookie{ name: 'a', value: 'b', domain: domain }
		assert cookie.str() == 'a=b; Domain=${domain}'
	}
	for domain in invalid_ipv4_domains {
		cookie := http.Cookie{ name: 'a', value: 'b', domain: domain }
		assert cookie.str() == 'a=b'
	}
}

// set_cookie returns the cookie that `Response.cookies()` reads from a response
// with the single field `Set-Cookie: <line>`.
fn set_cookie(line string) http.Cookie {
	response := http.parse_response('HTTP/1.1 200 OK\r\nSet-Cookie: ${line}\r\nContent-Length: 0\r\n\r\n') or {
		panic('parse_response failed for `${line}`: ${err}')
	}
	cookies := response.cookies()
	assert cookies.len == 1, line
	return cookies[0]
}

// assert_attributes_after_max_age_are_read checks the attributes that the test lines
// put after `Max-Age`: none of them may be lost, whatever the value of `Max-Age` is.
fn assert_attributes_after_max_age_are_read(c http.Cookie, line string) {
	assert c.name == 'a', line
	assert c.value == 'b', line
	assert c.http_only, line
	assert c.secure, line
	assert c.same_site == .same_site_lax_mode, line
}

const max_age_spellings = ['Max-Age', 'max-age', 'MAX-AGE']!

fn test_set_cookie_max_age_is_read() {
	// A value of zero or less means "delete now", which `Cookie.max_age` stores as -1.
	expected := {
		'1':          1
		'3600':       3600
		'+5':         5
		'2147483647': 2147483647
		'0':          -1
		'00':         -1
		'-0':         -1
		'-1':         -1
		'-3600':      -1
	}
	for name in max_age_spellings {
		for val, max_age in expected {
			line := 'a=b; ${name}=${val}; HttpOnly; Secure; SameSite=Lax'
			c := set_cookie(line)
			assert c.max_age == max_age, line
			assert c.unparsed.len == 0, line
			assert_attributes_after_max_age_are_read(c, line)
		}
	}
}

// A nonzero Max-Age must not start with a zero.
const invalid_max_age_values = ['03', '007', 'abc', '12abc', 'abc12', '', '+', '-', '--5', '1_000',
	'0x10', '3.5', '1e3', '5 0', '99999999999999999999', '-99999999999999999999']!

fn test_set_cookie_max_age_that_is_not_an_integer_stays_unparsed() {
	for val in invalid_max_age_values {
		line := 'a=b; Max-Age=${val}; HttpOnly; Secure; SameSite=Lax'
		c := set_cookie(line)
		assert c.max_age == 0, line
		assert c.unparsed == ['Max-Age=${val}'], line
		assert_attributes_after_max_age_are_read(c, line)
	}
	line := 'a=b; Max-Age; HttpOnly; Secure; SameSite=Lax'
	c := set_cookie(line)
	assert c.max_age == 0
	assert c.unparsed == ['Max-Age']
	assert_attributes_after_max_age_are_read(c, line)
}

fn test_set_cookie_max_age_wider_than_32_bits_is_not_clamped() {
	c := set_cookie('a=b; Max-Age=3153600000; Secure')
	assert c.secure
	if sizeof(int) > 4 {
		assert i64(c.max_age) == i64(3153600000)
		assert c.unparsed.len == 0
	} else {
		assert c.max_age == 0
		assert c.unparsed == ['Max-Age=3153600000']
	}
}

const max_age_position_cases = [
	'a=b; Max-Age=60; Path=/x; Domain=example.com; HttpOnly; Secure; SameSite=Strict',
	'a=b; Path=/x; Domain=example.com; Max-Age=60; HttpOnly; Secure; SameSite=Strict',
	'a=b; Path=/x; Domain=example.com; HttpOnly; Secure; SameSite=Strict; Max-Age=60',
	'a=b;Max-Age=60;Path=/x;Domain=example.com;HttpOnly;Secure;SameSite=Strict',
]!

fn test_set_cookie_max_age_at_any_position() {
	for line in max_age_position_cases {
		c := set_cookie(line)
		assert c.max_age == 60, line
		assert c.path == '/x', line
		assert c.domain == 'example.com', line
		assert c.http_only, line
		assert c.secure, line
		assert c.same_site == .same_site_strict_mode, line
		assert c.unparsed.len == 0, line
	}
}

fn test_set_cookie_repeated_max_age() {
	later := set_cookie('a=b; Max-Age=60; Max-Age=120')
	assert later.max_age == 120
	assert later.unparsed.len == 0
	// A value that cannot be read does not replace one that was.
	invalid := set_cookie('a=b; Max-Age=60; Max-Age=bogus; Secure')
	assert invalid.max_age == 60
	assert invalid.secure
	assert invalid.unparsed == ['Max-Age=bogus']
}

fn test_set_cookie_named_like_an_attribute_sets_no_attribute() {
	values := {
		'path':     'zzz'
		'Path':     '/'
		'domain':   'example.com'
		'secure':   '1'
		'httponly': 'x'
		'samesite': 'lax'
		'max-age':  '5'
		'Max-Age':  '0'
		'expires':  'Tue, 10 Nov 2009 23:00:00 GMT'
	}
	for name, value in values {
		line := '${name}=${value}'
		c := set_cookie(line)
		assert c.name == name, line
		assert c.value == value, line
		assert c.path == '', line
		assert c.domain == '', line
		assert c.expires.year == 0, line
		assert c.raw_expires == '', line
		assert c.max_age == 0, line
		assert !c.secure, line
		assert !c.http_only, line
		assert c.same_site == .same_site_not_set, line
		assert c.unparsed.len == 0, line
	}
}

fn test_set_cookie_named_like_an_attribute_keeps_its_real_attributes() {
	c := set_cookie('path=zzz; Path=/real; Max-Age=7; Secure')
	assert c.name == 'path'
	assert c.value == 'zzz'
	assert c.path == '/real'
	assert c.max_age == 7
	assert c.secure
	assert !c.http_only
	assert c.unparsed.len == 0
}

fn test_set_cookie_unparsed_holds_only_what_was_not_read() {
	assert set_cookie('a=b').unparsed.len == 0
	// The value of the cookie itself may be quoted; that is not an unread attribute.
	quoted := set_cookie('a="b c"; Secure')
	assert quoted.value == 'b c'
	assert quoted.unparsed.len == 0
	known :=
		set_cookie('a=b; Path=/; Domain=example.com; Expires=Tue, 10 Nov 2009 23:00:00 GMT; Max-Age=1; HttpOnly; Secure; SameSite=None')
	assert known.unparsed.len == 0
	unknown := set_cookie('a=b; Path=/; foo=bar; Secure; baz; Max-Age=x; Domain="quoted"')
	assert unknown.path == '/'
	assert unknown.secure
	assert unknown.domain == ''
	assert unknown.unparsed == ['foo=bar', 'baz', 'Max-Age=x', 'Domain="quoted"']
}

const roundtrip_same_site_modes = [http.SameSite.same_site_lax_mode, .same_site_strict_mode,
	.same_site_none_mode]!
const roundtrip_max_ages = [3600, 1, 0, -1]!

fn test_cookie_str_is_read_back_by_response_cookies() {
	for same_site in roundtrip_same_site_modes {
		for max_age in roundtrip_max_ages {
			c := http.Cookie{
				name:      'sid'
				value:     'abc123'
				path:      '/app'
				domain:    'example.com'
				expires:   time.unix(1257894000)
				max_age:   max_age
				secure:    true
				http_only: true
				same_site: same_site
			}
			line := c.str()
			parsed := set_cookie(line)
			assert parsed.name == c.name, line
			assert parsed.value == c.value, line
			assert parsed.path == c.path, line
			assert parsed.domain == c.domain, line
			assert parsed.expires.unix() == c.expires.unix(), line
			assert parsed.max_age == c.max_age, line
			assert parsed.secure, line
			assert parsed.http_only, line
			assert parsed.same_site == c.same_site, line
			assert parsed.unparsed.len == 0, line
			assert parsed.str() == line
		}
	}
	// Every negative `max_age` is written as `Max-Age=0`, which is read back as -1.
	negative := http.Cookie{
		name:    'sid'
		value:   'x'
		max_age: -3600
	}
	expired := set_cookie(negative.str())
	assert expired.max_age == -1
	assert expired.unparsed.len == 0
}

// RFC 6265 section 4.1.1 spells the Set-Cookie attributes `Path`, `Domain` and `Expires`,
// next to `Max-Age`, `HttpOnly` and `Secure`. Attribute names are case-insensitive for a
// reader (section 5.2), so `Response.cookies` has to accept any spelling.

fn parse_set_cookie(line string) !http.Cookie {
	response :=
		http.parse_response('HTTP/1.1 200 OK\r\nSet-Cookie: ${line}\r\nContent-Length: 0\r\n\r\n')!
	cookies := response.cookies()
	assert cookies.len == 1, line
	return cookies[0]
}

fn test_cookie_str_writes_every_attribute_in_the_rfc_6265_spelling() {
	cookie := http.Cookie{
		name:      'sid'
		value:     'abc'
		path:      '/p'
		domain:    'example.com'
		expires:   time.unix(1257894000)
		max_age:   3600
		http_only: true
		secure:    true
		same_site: .same_site_lax_mode
	}
	assert cookie.str() == 'sid=abc; Path=/p; Domain=example.com; Expires=Tue, 10 Nov 2009 23:00:00 GMT; Max-Age=3600; HttpOnly; Secure; SameSite=Lax'
}

fn test_cookie_str_writes_path_domain_and_expires_alone() {
	path_cookie := http.Cookie{
		name: 'c8'
		path: '/p'
	}
	assert path_cookie.str() == 'c8=; Path=/p'
	domain_cookie := http.Cookie{
		name:   'c8'
		domain: 'example.com'
	}
	assert domain_cookie.str() == 'c8=; Domain=example.com'
	expires_cookie := http.Cookie{
		name:    'c8'
		expires: time.unix(1257894000)
	}
	assert expires_cookie.str() == 'c8=; Expires=Tue, 10 Nov 2009 23:00:00 GMT'
}

const path_spellings = ['Path', 'path', 'PATH']!
const domain_spellings = ['Domain', 'domain', 'DOMAIN']!
const expires_spellings = ['Expires', 'expires', 'EXPIRES']!

fn test_response_cookies_read_path_domain_and_expires_in_any_case() {
	for attribute in path_spellings {
		cookie := parse_set_cookie('a=b; ${attribute}=/p')!
		assert cookie.path == '/p', attribute
		assert '${attribute}=/p' !in cookie.unparsed, attribute
	}
	for attribute in domain_spellings {
		cookie := parse_set_cookie('a=b; ${attribute}=example.com')!
		assert cookie.domain == 'example.com', attribute
		assert '${attribute}=example.com' !in cookie.unparsed, attribute
	}
	for attribute in expires_spellings {
		cookie := parse_set_cookie('a=b; ${attribute}=Tue, 10 Nov 2009 23:00:00 GMT')!
		assert cookie.expires.unix() == 1257894000, attribute
		assert cookie.raw_expires == 'Tue, 10 Nov 2009 23:00:00 GMT', attribute
		assert '${attribute}=Tue, 10 Nov 2009 23:00:00 GMT' !in cookie.unparsed, attribute
	}
}

fn test_response_cookies_read_back_path_domain_and_expires_written_by_str() {
	cookie := http.Cookie{
		name:    'sid'
		value:   'abc'
		path:    '/p'
		domain:  'example.com'
		expires: time.unix(1257894000)
	}
	for line in [cookie.str(),
		'sid=abc; path=/p; domain=example.com; expires=Tue, 10 Nov 2009 23:00:00 GMT',
		'sid=abc; PATH=/p; DOMAIN=example.com; EXPIRES=Tue, 10 Nov 2009 23:00:00 GMT'] {
		parsed := parse_set_cookie(line)!
		assert parsed.name == 'sid', line
		assert parsed.value == 'abc', line
		assert parsed.path == '/p', line
		assert parsed.domain == 'example.com', line
		assert parsed.expires.unix() == 1257894000, line
	}
}

fn test_response_cookie_whitespace_around_equals_is_trimmed() {
	mut h := http.new_header()
	h.add(.set_cookie, 'a = b; path = /x')
	resp := http.Response{
		header: h
	}
	cookies := resp.cookies()
	assert cookies.len == 1
	assert cookies[0].name == 'a'
	assert cookies[0].value == 'b'
	assert cookies[0].path == '/x'
}
