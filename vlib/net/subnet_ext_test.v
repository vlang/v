module net

fn test_parse_cidr6_and_contains() {
	n := parse_cidr6('2001:db8:abcd::1/32')!
	assert n.prefix == 32
	assert n.network() == '2001:db8::'
	assert n.contains('2001:db8:ffff::1')
	assert !n.contains('2001:db9::1')
	assert n.size() == u128(1) << u128(96)

	host := parse_cidr6('2001:db8::1/128')!
	assert host.network() == '2001:db8::1'
	assert host.size() == 1
	assert host.contains('2001:db8::1')
	assert !host.contains('2001:db8::2')

	all := parse_cidr6('::/0')!
	assert all.contains('::1')
	assert all.contains('ffff::')

	mapped := parse_cidr6('::ffff:192.0.2.128/120')!
	assert mapped.contains('::ffff:192.0.2.200')
	assert !mapped.contains('::ffff:192.0.3.1')
}

fn test_parse_cidr6_errors() {
	for input in ['2001:db8::', '2001:db8::/129', 'not-an-ip/32', '2001:db8::/-1', '2001:db8::/abc'] {
		if _ := parse_cidr6(input) {
			assert false, 'expected error for `${input}`'
		}
	}
}

fn test_subnets_and_exclude() {
	outer := parse_cidr('192.168.0.0/24')!
	parts := subnets(outer, 26)!
	assert parts.len == 4
	assert parts[0].network() == '192.168.0.0'
	assert parts[3].network() == '192.168.0.192'
	assert parts[3].broadcast() == '192.168.0.255'

	inner := parse_cidr('192.168.0.64/26')!
	rest := exclude(outer, inner)!
	assert rest.len == 2
	assert rest[0].network() == '192.168.0.0'
	assert rest[0].broadcast() == '192.168.0.63'
	assert rest[1].network() == '192.168.0.128'
	assert rest[1].broadcast() == '192.168.0.255'

	first := exclude(outer, parse_cidr('192.168.0.0/25')!)!
	assert first.len == 1
	assert first[0].network() == '192.168.0.128'

	if _ := exclude(outer, parse_cidr('10.0.0.0/8')!) {
		assert false, 'expected error for non-nested exclusion'
	}
	if _ := subnets(outer, 23) {
		assert false, 'expected error for longer parent prefix'
	}
}

fn test_summarize() {
	nets := [
		parse_cidr('192.168.0.0/25')!,
		parse_cidr('192.168.0.128/25')!,
		parse_cidr('10.0.0.0/8')!,
	]
	summary := summarize(nets)!
	assert summary.len == 2
	assert summary[0].network() == '10.0.0.0' && summary[0].prefix == 8
	assert summary[1].network() == '192.168.0.0' && summary[1].prefix == 24
	assert summarize([]IPNet{})!.len == 0
}

fn test_is_special_purpose() {
	for ip in [
		'0.0.0.0',
		'10.1.2.3',
		'127.0.0.1',
		'172.16.0.1',
		'192.168.1.1',
		'100.64.0.1',
		'169.254.1.1',
		'192.0.2.1',
		'198.51.100.1',
		'203.0.113.1',
		'198.18.0.1',
		'224.0.0.1',
		'::1',
		'fc00::1',
		'fd12::1',
		'fe80::1',
		'ff02::1',
		'2001:db8::1',
		'64:ff9b::192.0.2.1',
	] {
		assert is_special_purpose(ip), '${ip} should be special-purpose'
	}
	for ip in ['8.8.8.8', '1.1.1.1', '93.184.216.34', '2001:4860:4860::8888'] {
		assert !is_special_purpose(ip), '${ip} should not be special-purpose'
	}
}
