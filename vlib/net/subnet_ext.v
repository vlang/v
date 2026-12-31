module net

// IP6Net is a parsed IPv6 CIDR block, e.g. `2001:db8::/32`: the
// 16 network bytes and prefix length 0..128. It complements IPNet,
// which covers IPv4 only.
pub struct IP6Net {
pub:
	addr   [16]u8
	prefix int
}

// parse_cidr6 parses an IPv6 CIDR literal 'address/prefix' with prefix 0..128.
// The host bits of address are ignored; network() returns the masked address.
pub fn parse_cidr6(s string) !IP6Net {
	sep := s.last_index('/') or { return error('net: CIDR `${s}` is missing a prefix') }
	raw_addr := s[..sep]
	if !is_ipv6(raw_addr) {
		return error('net: bad IPv6 address `${raw_addr}`')
	}
	raw_prefix := s[sep + 1..]
	if !is_all_digits(raw_prefix) {
		return error('net: CIDR `${s}` has a bad prefix')
	}
	mut prefix := 0
	for c in raw_prefix.bytes() {
		prefix = prefix * 10 + int(c - `0`)
		if prefix > 128 {
			return error('net: CIDR prefix ${raw_prefix} out of range 0..128')
		}
	}
	bytes := parse_ipv6_to_bytes(raw_addr)!
	mut masked := [16]u8{}
	for i in 0 .. 16 {
		masked[i] = bytes[i] & ipv6_mask_byte(prefix, i)
	}
	return IP6Net{masked, prefix}
}

// ipv6_mask_byte returns byte `i` (0..15) of the network mask for an IPv6 prefix length.
fn ipv6_mask_byte(prefix int, i int) u8 {
	bits := prefix - i * 8 // how many bits of this byte belong to the network
	if bits >= 8 {
		return 0xFF
	}
	if bits <= 0 {
		return 0
	}
	return u8(u32(0xFF) << u32(8 - bits))
}

// network returns the canonical RFC 5952 text form of the network address.
pub fn (n &IP6Net) network() string {
	return canonical_ipv6_from_bytes(n.addr[..]) or { return '' }
}

// contains reports whether the IPv6 address literal lies in the block.
// Malformed input is simply not contained.
pub fn (n &IP6Net) contains(addr string) bool {
	bytes := parse_ipv6_to_bytes(addr) or { return false }
	for i in 0 .. 16 {
		if (bytes[i] ^ n.addr[i]) & ipv6_mask_byte(n.prefix, i) != 0 {
			return false
		}
	}
	return true
}

// size returns the number of addresses in the block. It returns an error for a /0 block,
// because its 2^128 addresses do not fit in a u128.
pub fn (n &IP6Net) size() !u128 {
	if n.prefix == 0 {
		return error('net: the size of an IPv6 /0 block does not fit in u128')
	}
	return u128(1) << u32(128 - n.prefix)
}

// ipv4_mask returns a contiguous prefix mask for prefix 0..32.
fn ipv4_mask(prefix int) u32 {
	if prefix <= 0 {
		return 0
	}
	return u32(0xFFFFFFFF) << u32(32 - prefix)
}

// ipv4_block returns the IPv4 block of length `prefix` that contains `ip`. The `ip` field of the
// result is the network address.
fn ipv4_block(ip u32, prefix int) IPNet {
	mask := ipv4_mask(prefix)
	network := ip & mask
	return IPNet{network, prefix, mask, network, network | ~mask}
}

// subnets splits the block into its 2^(new_prefix - n.prefix) equal subnets of length
// new_prefix, in address order. All of them are returned in one array, so it returns an error for
// a split into more than 2^30 subnets, and for a new_prefix outside n.prefix..32.
pub fn (n &IPNet) subnets(new_prefix int) ![]IPNet {
	if new_prefix < n.prefix || new_prefix > 32 {
		return error('net: subnet prefix ${new_prefix} outside ${n.prefix}..32')
	}
	extra_bits := new_prefix - n.prefix
	if extra_bits > 30 {
		return error('net: splitting a /${n.prefix} into /${new_prefix} gives too many subnets')
	}
	count := 1 << extra_bits
	step := u64(1) << u32(32 - new_prefix)
	mut out := []IPNet{cap: count}
	for i in 0 .. count {
		out << ipv4_block(u32(u64(n.network_) + u64(i) * step), new_prefix)
	}
	return out
}

// exclude returns the CIDR blocks that cover the block without the addresses of `inner`, in
// address order. There is one block for each bit between the two prefix lengths, so the result
// has inner.prefix - n.prefix blocks, and is empty when both blocks are the same.
// It returns an error if `inner` does not lie completely inside the block.
pub fn (n &IPNet) exclude(inner IPNet) ![]IPNet {
	if inner.prefix < n.prefix || inner.network_ & n.mask != n.network_ {
		return error('net: ${inner.network()}/${inner.prefix} is not inside ${n.network()}/${n.prefix}')
	}
	mut out := []IPNet{cap: inner.prefix - n.prefix}
	// Halve the block until only `inner` is left, and keep the half without it at each step.
	for prefix in n.prefix + 1 .. inner.prefix + 1 {
		sibling_bit := u32(1) << u32(32 - prefix)
		out << ipv4_block(inner.network_ ^ sibling_bit, prefix)
	}
	out.sort(a.network_ < b.network_)
	return out
}

// summarize merges overlapping and adjacent IPv4 CIDR blocks into the smallest list of blocks
// that covers exactly the same addresses, in address order. Adjacent blocks merge only when
// they are the two halves of one shorter block: 10.0.1.0/24 and 10.0.2.0/24 stay separate.
pub fn summarize(nets []IPNet) []IPNet {
	mut sorted := nets.clone()
	sorted.sort_with_compare(compare_ipv4_blocks)
	mut out := []IPNet{}
	for net in sorted {
		if out.len > 0 && net.network_ <= out.last().broadcast_ {
			continue // CIDR blocks nest or are disjoint, so the previous block contains this one
		}
		mut block := ipv4_block(net.network_, net.prefix)
		// A merged block can be the second half of a still shorter one, so look back again.
		for out.len > 0 && are_ipv4_siblings(out.last(), block) {
			block = ipv4_block(out.pop().network_, block.prefix - 1)
		}
		out << block
	}
	return out
}

// compare_ipv4_blocks orders blocks by network address, and larger blocks first.
fn compare_ipv4_blocks(a &IPNet, b &IPNet) int {
	if a.network_ != b.network_ {
		return if a.network_ < b.network_ { -1 } else { 1 }
	}
	return a.prefix - b.prefix
}

// are_ipv4_siblings reports whether two blocks are the two halves of one shorter block.
fn are_ipv4_siblings(a IPNet, b IPNet) bool {
	return a.prefix == b.prefix && a.prefix > 0
		&& a.network_ ^ b.network_ == u32(1) << u32(32 - a.prefix)
}

// SpecialIPv4Range is an IPv4 block in the table of special-purpose ranges.
struct SpecialIPv4Range {
	network u32
	prefix  int
}

// SpecialIPv6Range is its IPv6 counterpart, with the network address as two 64-bit halves.
struct SpecialIPv6Range {
	high   u64
	low    u64
	prefix int
}

// special_ipv4_ranges lists the ranges documented on is_special_purpose. A more specific registry
// entry inside a listed range, like 192.0.0.8/32 or 255.255.255.255/32, is not repeated.
// Both tables are fixed arrays of literals, so they cost nothing at the start of a program.
const special_ipv4_ranges = [
	SpecialIPv4Range{0x00000000, 8}, // 0.0.0.0/8: "this network", RFC 791
	SpecialIPv4Range{0x0a000000, 8}, // 10.0.0.0/8: private use, RFC 1918
	SpecialIPv4Range{0x64400000, 10}, // 100.64.0.0/10: shared address space (CGNAT), RFC 6598
	SpecialIPv4Range{0x7f000000, 8}, // 127.0.0.0/8: loopback, RFC 1122
	SpecialIPv4Range{0xa9fe0000, 16}, // 169.254.0.0/16: link-local, RFC 3927
	SpecialIPv4Range{0xac100000, 12}, // 172.16.0.0/12: private use, RFC 1918
	SpecialIPv4Range{0xc0000000, 24}, // 192.0.0.0/24: IETF protocol assignments, RFC 6890
	SpecialIPv4Range{0xc0000200, 24}, // 192.0.2.0/24: documentation (TEST-NET-1), RFC 5737
	SpecialIPv4Range{0xc01fc400, 24}, // 192.31.196.0/24: AS112-v4, RFC 7535
	SpecialIPv4Range{0xc034c100, 24}, // 192.52.193.0/24: AMT, RFC 7450
	SpecialIPv4Range{0xc0586300, 24}, // 192.88.99.0/24: deprecated 6to4 relay anycast, RFC 7526
	SpecialIPv4Range{0xc0a80000, 16}, // 192.168.0.0/16: private use, RFC 1918
	SpecialIPv4Range{0xc0af3000, 24}, // 192.175.48.0/24: direct delegation AS112 service, RFC 7534
	SpecialIPv4Range{0xc6120000, 15}, // 198.18.0.0/15: benchmarking, RFC 2544
	SpecialIPv4Range{0xc6336400, 24}, // 198.51.100.0/24: documentation (TEST-NET-2), RFC 5737
	SpecialIPv4Range{0xcb007100, 24}, // 203.0.113.0/24: documentation (TEST-NET-3), RFC 5737
	SpecialIPv4Range{0xe0000000, 4}, // 224.0.0.0/4: multicast, RFC 5771
	SpecialIPv4Range{0xf0000000, 4}, // 240.0.0.0/4: reserved, and the limited broadcast address, RFC 1112 and RFC 8190
]!

// special_ipv6_ranges is the IPv6 counterpart of special_ipv4_ranges.
const special_ipv6_ranges = [
	SpecialIPv6Range{0x0, 0x0, 96}, // ::/96: unspecified, loopback and deprecated IPv4-compatible, RFC 4291
	SpecialIPv6Range{0x0, 0xffff00000000, 96}, // ::ffff:0:0/96: IPv4-mapped, RFC 4291
	SpecialIPv6Range{0x64ff9b00000000, 0x0, 96}, // 64:ff9b::/96: IPv4-IPv6 translation, RFC 6052
	SpecialIPv6Range{0x64ff9b00010000, 0x0, 48}, // 64:ff9b:1::/48: local-use IPv4-IPv6 translation, RFC 8215
	SpecialIPv6Range{0x100000000000000, 0x0, 64}, // 100::/64: discard-only, RFC 6666
	SpecialIPv6Range{0x100000000000001, 0x0, 64}, // 100:0:0:1::/64: dummy prefix, RFC 9780
	SpecialIPv6Range{0x2001000000000000, 0x0, 23}, // 2001::/23: IETF protocol assignments (Teredo, ORCHIDv2, DRIP, ...), RFC 2928
	SpecialIPv6Range{0x20010db800000000, 0x0, 32}, // 2001:db8::/32: documentation, RFC 3849
	SpecialIPv6Range{0x2002000000000000, 0x0, 16}, // 2002::/16: 6to4, RFC 3056
	SpecialIPv6Range{0x2620004f80000000, 0x0, 48}, // 2620:4f:8000::/48: direct delegation AS112 service, RFC 7534
	SpecialIPv6Range{0x3fff000000000000, 0x0, 20}, // 3fff::/20: documentation, RFC 9637
	SpecialIPv6Range{0x5f00000000000000, 0x0, 16}, // 5f00::/16: segment routing (SRv6) SIDs, RFC 9602
	SpecialIPv6Range{0xfc00000000000000, 0x0, 7}, // fc00::/7: unique-local, RFC 4193
	SpecialIPv6Range{0xfe80000000000000, 0x0, 10}, // fe80::/10: link-local, RFC 4291
	SpecialIPv6Range{0xfec0000000000000, 0x0, 10}, // fec0::/10: deprecated site-local, RFC 3879
	SpecialIPv6Range{0xff00000000000000, 0x0, 8}, // ff00::/8: multicast, RFC 4291
]!

// ipv6_mask_half returns 64 bits of a network mask, of which the first `bits` bits are set.
fn ipv6_mask_half(bits int) u64 {
	if bits <= 0 {
		return 0
	}
	return if bits >= 64 { max_u64 } else { max_u64 << u32(64 - bits) }
}

// is_special_purpose reports whether ip is an address with a special purpose, instead of an
// ordinary public unicast address. Malformed input returns false, so check it with is_ip first.
//
// It covers these ranges of the IANA IPv4 and IPv6 Special-Purpose Address Registries (RFC 6890),
// including the entries that the registries mark as globally reachable:
// - IPv4: 0.0.0.0/8, 10.0.0.0/8, 100.64.0.0/10, 127.0.0.0/8, 169.254.0.0/16, 172.16.0.0/12,
//   192.0.0.0/24, 192.0.2.0/24, 192.31.196.0/24, 192.52.193.0/24, 192.88.99.0/24, 192.168.0.0/16,
//   192.175.48.0/24, 198.18.0.0/15, 198.51.100.0/24, 203.0.113.0/24, 240.0.0.0/4
// - IPv6: ::/128, ::1/128, ::ffff:0:0/96, 64:ff9b::/96, 64:ff9b:1::/48, 100::/64, 100:0:0:1::/64,
//   2001::/23, 2001:db8::/32, 2002::/16, 2620:4f:8000::/48, 3fff::/20, 5f00::/16, fc00::/7, fe80::/10
//
// It also covers ranges outside these registries: multicast (224.0.0.0/4 and ff00::/8), and
// the deprecated IPv4-compatible (::/96) and site-local (fec0::/10) IPv6 addresses.
// An IPv4-mapped IPv6 address is always special, whatever IPv4 address it embeds.
pub fn is_special_purpose(ip string) bool {
	if addr := parse_ip(ip) {
		for r in special_ipv4_ranges {
			if addr & ipv4_mask(r.prefix) == r.network {
				return true
			}
		}
		return false
	}
	bytes := parse_ipv6_to_bytes(ip) or { return false }
	mut high, mut low := u64(0), u64(0)
	for i in 0 .. 8 {
		high = high << 8 | bytes[i]
		low = low << 8 | bytes[i + 8]
	}
	for r in special_ipv6_ranges {
		if high & ipv6_mask_half(r.prefix) == r.high && low & ipv6_mask_half(r.prefix - 64) == r.low {
			return true
		}
	}
	return false
}
