module net

// is_ipv4 and is_ipv6 are the predicates callers use to decide whether a
// string is already an address or still needs name resolution. They must
// agree with the parsers that later consume the string: a true answer has
// to mean the address parses, and a false one that it does not.

fn test_is_ipv4_accepts_only_dotted_quads() {
	assert is_ipv4('0.0.0.0')
	assert is_ipv4('127.0.0.1')
	assert is_ipv4('255.255.255.255')
	for s in ['', '1.2.3', '1.2.3.4.5', '1..2.3', '256.1.1.1', '01.2.3.4', '1.2.3.4 ', ' 1.2.3.4',
		'1.2.3.-1', '1.2.3.4:80', '::1', 'localhost'] {
		assert !is_ipv4(s), 'is_ipv4(`${s}`) must be false'
	}
}

fn test_is_ipv6_accepts_rfc4291_forms() {
	assert is_ipv6('::')
	assert is_ipv6('::1')
	assert is_ipv6('1::')
	assert is_ipv6('2001:db8::1')
	assert is_ipv6('2001:0db8:0000:0000:0000:0000:0000:0001')
	assert is_ipv6('1:2:3:4:5:6:7:8')
	assert is_ipv6('::ffff:192.0.2.1')
	assert is_ipv6('64:ff9b::192.0.2.33')
	for s in ['', '[::1]', '::1%eth0', '1::2::3', '1:2:3:4:5:6:7:8:9', '12345::1', '::ffff:1.2.3.999',
		'127.0.0.1', 'not an ip'] {
		assert !is_ipv6(s), 'is_ipv6(`${s}`) must be false'
	}
}

fn test_is_ip_combines_both_families() {
	assert is_ip('127.0.0.1')
	assert is_ip('::1')
	assert is_ip('::')
	assert !is_ip('')
	assert !is_ip('example.com')
	assert !is_ip('1.2.3.4:80')
	assert !is_ip('[::1]')
}
