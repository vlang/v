module net

fn test_parse_cidr6_and_contains() {
	n := parse_cidr6('2001:db8:abcd::1/32')!
	assert n.prefix == 32
	assert n.network() == '2001:db8::'
	assert n.contains('2001:db8:ffff::1')
	assert !n.contains('2001:db9::1')
	assert n.size()! == u128(1) << u128(96)

	host := parse_cidr6('2001:db8::1/128')!
	assert host.network() == '2001:db8::1'
	assert host.size()! == 1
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
	parts := outer.subnets(26)!
	assert parts.len == 4
	assert parts[0].network() == '192.168.0.0'
	assert parts[3].network() == '192.168.0.192'
	assert parts[3].broadcast() == '192.168.0.255'

	inner := parse_cidr('192.168.0.64/26')!
	rest := outer.exclude(inner)!
	assert rest.len == 2
	assert rest[0].network() == '192.168.0.0'
	assert rest[0].broadcast() == '192.168.0.63'
	assert rest[1].network() == '192.168.0.128'
	assert rest[1].broadcast() == '192.168.0.255'

	first := outer.exclude(parse_cidr('192.168.0.0/25')!)!
	assert first.len == 1
	assert first[0].network() == '192.168.0.128'

	if _ := outer.exclude(parse_cidr('10.0.0.0/8')!) {
		assert false, 'expected error for non-nested exclusion'
	}
	if _ := outer.subnets(23) {
		assert false, 'expected error for longer parent prefix'
	}
}

fn test_summarize() {
	nets := [
		parse_cidr('192.168.0.0/25')!,
		parse_cidr('192.168.0.128/25')!,
		parse_cidr('10.0.0.0/8')!,
	]
	summary := summarize(nets)
	assert summary.len == 2
	assert summary[0].network() == '10.0.0.0' && summary[0].prefix == 8
	assert summary[1].network() == '192.168.0.0' && summary[1].prefix == 24
	assert summarize([]IPNet{}).len == 0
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

// cidrs returns the blocks as 'network/prefix' strings, after checking that every block is a
// real CIDR block: all its fields must be what parse_cidr gives for its own text.
fn cidrs(nets []IPNet) []string {
	mut out := []string{}
	for n in nets {
		text := '${n.network()}/${n.prefix}'
		assert n == parse_cidr(text) or { panic(err) }
		out << text
	}
	return out
}

fn covers(nets []IPNet, addr u32) bool {
	return nets.any(it.contains(format_ip(addr)))
}

fn test_cidr6_partial_byte_prefixes() {
	for input, network in {
		'2001:db8::/31':       '2001:db8::'
		'2001:db8::/29':       '2001:db8::'
		'2001:dbf:ffff::1/29': '2001:db8::'
		'fc00::/7':            'fc00::'
		'fdff::1/7':           'fc00::'
		'febf::1/10':          'fe80::'
	} {
		assert parse_cidr6(input)!.network() == network, input
	}
	pair := parse_cidr6('2001:db8::/127')!
	assert pair.contains('2001:db8::1')
	assert !pair.contains('2001:db8::2')
}

// reference_bit returns bit `i` of an address, counting from the most significant one.
fn reference_bit(bytes []u8, i int) int {
	return int(bytes[i / 8] >> (7 - i % 8)) & 1
}

fn test_cidr6_all_prefixes_match_a_bitwise_reference() {
	for addr in ['ffff:ffff:ffff:ffff:ffff:ffff:ffff:ffff', '::',
		'2001:db8:a5a5:5a5a:1234:8765:fedc:89ab'] {
		bytes := parse_ipv6_to_bytes(addr)!
		// flipped[i] is the address with only bit i changed.
		mut flipped := []string{}
		for i in 0 .. 128 {
			mut other := bytes.clone()
			other[i / 8] ^= u8(1 << (7 - i % 8))
			flipped << canonical_ipv6_from_bytes(other)!
		}
		for prefix in 0 .. 129 {
			n := parse_cidr6('${addr}/${prefix}')!
			network := parse_ipv6_to_bytes(n.network())!
			for i in 0 .. 128 {
				expected := if i < prefix { reference_bit(bytes, i) } else { 0 }
				assert reference_bit(network, i) == expected, '${addr}/${prefix} bit ${i}'
				assert n.contains(flipped[i]) == (i >= prefix), '${addr}/${prefix} has ${flipped[i]}'
			}
			assert n.contains(addr)
		}
	}
}

fn test_cidr6_size() {
	mut expected := u128(1)
	for prefix := 128; prefix > 0; prefix-- {
		assert parse_cidr6('::/${prefix}')!.size()! == expected
		expected *= u128(2)
	}
	if size := parse_cidr6('::/0')!.size() {
		assert false, 'expected an error for the size of ::/0, got ${size}'
	}
}

fn test_subnets_tile_the_block() {
	for prefix in 0 .. 33 {
		outer := parse_cidr('203.77.181.93/${prefix}')!
		for new_prefix in prefix .. int_min(prefix + 8, 32) + 1 {
			parts := outer.subnets(new_prefix)!
			assert parts.len == 1 << (new_prefix - prefix)
			assert cidrs(parts).len == parts.len
			mut next := u64(outer.network_)
			for part in parts {
				assert part.prefix == new_prefix
				assert u64(part.network_) == next
				next += part.size()
			}
			assert next == u64(outer.broadcast_) + 1
		}
	}
	all := parse_cidr('0.0.0.0/0')!
	for new_prefix in [-1, 31, 32, 33] {
		if _ := all.subnets(new_prefix) {
			assert false, 'expected an error for splitting a /0 into /${new_prefix}'
		}
	}
}

fn test_exclude_returns_cidr_blocks() {
	outer := parse_cidr('192.168.0.0/24')!
	rest := outer.exclude(parse_cidr('192.168.0.64/26')!)!
	assert cidrs(rest) == ['192.168.0.0/26', '192.168.0.128/25']
	assert !covers(rest, parse_ip('192.168.0.70')!)
	assert covers(rest, parse_ip('192.168.0.200')!)
	assert outer.exclude(outer)! == []

	// Everything except one address needs one block for each prefix length.
	for ip in ['0.0.0.0', '255.255.255.255', '203.77.181.93'] {
		blocks := parse_cidr('0.0.0.0/0')!.exclude(parse_cidr('${ip}/32')!)!
		assert cidrs(blocks).len == 32
		mut total := u64(0)
		for block in blocks {
			assert !block.contains(ip)
			total += block.size()
		}
		assert total == u64(1) << 32 - 1
	}
}

fn test_exclude_membership_for_all_nested_blocks() {
	base := parse_ip('10.0.0.64')!
	for outer_prefix in 27 .. 33 {
		outer := ipv4_block(base, outer_prefix)
		for inner_prefix in outer_prefix .. 33 {
			for inner in outer.subnets(inner_prefix)! {
				rest := outer.exclude(inner)!
				assert cidrs(rest).len == inner_prefix - outer_prefix
				for addr in base - 2 .. base + 34 {
					ip := format_ip(addr)
					expected := outer.contains(ip) && !inner.contains(ip)
					holders := rest.filter(it.contains(ip)).len
					assert holders == int(expected), '${cidrs([outer, inner])}: ${ip}'
				}
			}
		}
	}
}

fn test_summarize_keeps_adjacent_blocks_that_are_not_siblings() {
	nets := [parse_cidr('10.0.1.0/24')!, parse_cidr('10.0.2.0/24')!]
	summary := summarize(nets)
	assert cidrs(summary) == ['10.0.1.0/24', '10.0.2.0/24']
	assert covers(summary, parse_ip('10.0.2.5')!)
}

fn test_summarize_merges_repeatedly() {
	nets := [parse_cidr('10.0.0.192/26')!, parse_cidr('10.0.0.0/25')!, parse_cidr('10.0.0.128/26')!]
	assert cidrs(summarize(nets)) == ['10.0.0.0/24']
	assert cidrs(summarize([parse_cidr('128.0.0.0/1')!, parse_cidr('0.0.0.0/1')!])) == ['0.0.0.0/0']
	// The host bits of the input do not survive, not even for a block that merges with nothing.
	assert cidrs(summarize([parse_cidr('10.0.0.77/24')!])) == ['10.0.0.0/24']
}

// min_blocks returns the smallest number of CIDR blocks that covers the addresses set in the
// low `size` bits of `set`.
fn min_blocks(set u32, size int) int {
	full := (u32(1) << size) - 1
	if set & full == 0 {
		return 0
	}
	if set & full == full {
		return 1
	}
	return min_blocks(set, size / 2) + min_blocks(set >> (size / 2), size / 2)
}

fn test_summarize_membership_for_all_sets_of_blocks() {
	// All the 15 blocks inside a /29, and so all the 2^15 sets of them.
	outer := parse_cidr('10.0.0.8/29')!
	mut blocks := []IPNet{}
	for prefix in 29 .. 33 {
		blocks << outer.subnets(prefix)!
	}
	assert blocks.len == 15
	mut covered := []u32{len: blocks.len} // the addresses of each block, as a bit set
	for i, block in blocks {
		for addr in block.network_ .. block.broadcast_ + 1 {
			covered[i] |= u32(1) << (addr - outer.network_)
		}
	}
	for chosen in 0 .. 1 << blocks.len {
		mut nets := []IPNet{}
		mut expected := u32(0)
		for i := blocks.len - 1; i >= 0; i-- { // small blocks first, so the input is not sorted
			if chosen & (1 << i) != 0 {
				nets << blocks[i]
				expected |= covered[i]
			}
		}
		summary := summarize(nets)
		mut actual := u32(0)
		for block in summary {
			assert block == ipv4_block(block.network_, block.prefix)
			assert block.prefix >= outer.prefix && block.network_ & outer.mask == outer.network_
			for addr in block.network_ .. block.broadcast_ + 1 {
				actual |= u32(1) << (addr - outer.network_)
			}
		}
		assert actual == expected, '${cidrs(nets)} -> ${cidrs(summary)}'
		assert summary.len == min_blocks(expected, 8), '${cidrs(nets)} -> ${cidrs(summary)}'
	}
}

// The first and last address of each documented range are special, and their outer neighbours
// are not, unless they belong to the next range.
fn test_is_special_purpose_range_boundaries() {
	for range in [
		['0.0.0.0', '0.255.255.255'],
		['10.0.0.0', '10.255.255.255'],
		['100.64.0.0', '100.127.255.255'],
		['127.0.0.0', '127.255.255.255'],
		['169.254.0.0', '169.254.255.255'],
		['172.16.0.0', '172.31.255.255'],
		['192.0.0.0', '192.0.0.255'],
		['192.0.2.0', '192.0.2.255'],
		['192.31.196.0', '192.31.196.255'],
		['192.52.193.0', '192.52.193.255'],
		['192.88.99.0', '192.88.99.255'],
		['192.168.0.0', '192.168.255.255'],
		['192.175.48.0', '192.175.48.255'],
		['198.18.0.0', '198.19.255.255'],
		['198.51.100.0', '198.51.100.255'],
		['203.0.113.0', '203.0.113.255'],
		['224.0.0.0', '255.255.255.255'],
	] {
		first, last := parse_ip(range[0])!, parse_ip(range[1])!
		assert is_special_purpose(range[0]), range[0]
		assert is_special_purpose(range[1]), range[1]
		if first > 0 {
			assert !is_special_purpose(format_ip(first - 1)), 'before ${range[0]}'
		}
		if last < max_u32 {
			assert !is_special_purpose(format_ip(last + 1)), 'after ${range[1]}'
		}
	}
	for ip in ['::', '::1', '::c000:201', '::ffff:0.0.0.0', '::ffff:8.8.8.8', '::ffff:255.255.255.255',
		'64:ff9b::', '64:ff9b::ffff:ffff', '64:ff9b:1::', '64:ff9b:1:ffff:ffff:ffff:ffff:ffff',
		'100::', '100::1', '100::ffff:ffff:ffff:ffff', '100:0:0:1::', '100:0:0:1:ffff:ffff:ffff:ffff',
		'2001::', '2001:1::1', '2001:2::1', '2001:3::1', '2001:4:112::1', '2001:1f::1', '2001:20::1',
		'2001:30::1', '2001:1ff:ffff:ffff:ffff:ffff:ffff:ffff', '2001:db8::',
		'2001:db8:ffff:ffff:ffff:ffff:ffff:ffff', '2002::', '2002:c000:204::1',
		'2002:ffff:ffff:ffff:ffff:ffff:ffff:ffff', '2620:4f:8000::',
		'2620:4f:8000:ffff:ffff:ffff:ffff:ffff', '3fff::', '3fff:fff:ffff:ffff:ffff:ffff:ffff:ffff',
		'5f00::', '5f00:ffff:ffff:ffff:ffff:ffff:ffff:ffff', 'fc00::',
		'fdff:ffff:ffff:ffff:ffff:ffff:ffff:ffff', 'fe80::', 'fec0::', 'ff00::',
		'ffff:ffff:ffff:ffff:ffff:ffff:ffff:ffff'] {
		assert is_special_purpose(ip), '${ip} should be special-purpose'
	}
	for ip in ['::1:0:0', '::fffe:ffff:ffff', '::1:0:0:0', '64:ff9a:ffff:ffff:ffff:ffff:ffff:ffff',
		'64:ff9b::1:0:0', '64:ff9b:0:ffff:ffff:ffff:ffff:ffff', '64:ff9b:2::',
		'ff:ffff:ffff:ffff:ffff:ffff:ffff:ffff', '100:0:0:2::',
		'2000:ffff:ffff:ffff:ffff:ffff:ffff:ffff', '2001:200::',
		'2001:db7:ffff:ffff:ffff:ffff:ffff:ffff', '2001:db9::',
		'2001:ffff:ffff:ffff:ffff:ffff:ffff:ffff', '2003::', '2620:4f:7fff:ffff:ffff:ffff:ffff:ffff',
		'2620:4f:8001::', '3ffe:ffff:ffff:ffff:ffff:ffff:ffff:ffff', '3fff:1000::',
		'5eff:ffff:ffff:ffff:ffff:ffff:ffff:ffff', '5f01::', 'fbff:ffff:ffff:ffff:ffff:ffff:ffff:ffff',
		'fe00::', 'fe7f:ffff:ffff:ffff:ffff:ffff:ffff:ffff'] {
		assert !is_special_purpose(ip), '${ip} should not be special-purpose'
	}
	for ip in ['192.2.3.4', '192.0.66.1', '192.0.1.1', '', '10.0.0', '10.0.0.0/8', 'fe80::1::'] {
		assert !is_special_purpose(ip), '`${ip}` should not be special-purpose'
	}
}
