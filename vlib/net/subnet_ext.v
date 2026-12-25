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
		bit := i * 8
		if bit + 8 <= prefix {
			masked[i] = bytes[i]
		} else if bit < prefix {
			keep := u8(8 - (prefix - bit))
			masked[i] = bytes[i] & (u8(0xFF) << (8 - keep))
		}
	}
	return IP6Net{masked, prefix}
}

// network returns the canonical RFC 5952 text form of the network address.
pub fn (n &IP6Net) network() string {
	return canonical_ipv6_from_bytes(n.addr[..]) or { return '' }
}

// contains reports whether the IPv6 address literal lies in the block.
// Malformed input is simply not contained.
pub fn (n &IP6Net) contains(addr string) bool {
	if !is_ipv6(addr) {
		return false
	}
	bytes := parse_ipv6_to_bytes(addr) or { return false }
	for i in 0 .. 16 {
		bit := i * 8
		if bit + 8 <= n.prefix {
			if bytes[i] != n.addr[i] {
				return false
			}
		} else if bit < n.prefix {
			keep := u8(8 - (n.prefix - bit))
			mask := u8(0xFF) << (8 - keep)
			if (bytes[i] & mask) != (n.addr[i] & mask) {
				return false
			}
		}
	}
	return true
}

// size returns the number of addresses in the block.
pub fn (n &IP6Net) size() u128 {
	return u128(1) << u128(128 - n.prefix)
}

// ipv4_mask returns a contiguous prefix mask for prefix 0..32.
fn ipv4_mask(prefix int) u32 {
	if prefix <= 0 {
		return 0
	}
	return u32(0xFFFFFFFF) << u32(32 - prefix)
}

// subnets splits an IPv4 block into 2^(new_prefix - outer.prefix) equal
// subnets of length new_prefix.
pub fn subnets(outer IPNet, new_prefix int) ![]IPNet {
	if new_prefix < outer.prefix || new_prefix > 32 {
		return error('net: subnet prefix ${new_prefix} outside ${outer.prefix}..32')
	}
	mut out := []IPNet{cap: 1 << u32(new_prefix - outer.prefix)}
	step := u64(1) << u64(32 - new_prefix)
	for start := u64(outer.network_); start <= u64(outer.broadcast_); start += step {
		ip := u32(start)
		mask := ipv4_mask(new_prefix)
		out << IPNet{ip, new_prefix, mask, ip & mask, (ip & mask) | ~mask}
	}
	return out
}

// exclude removes inner from outer, returning the remaining CIDR blocks.
// inner must lie completely inside outer; at most two blocks result.
pub fn exclude(outer IPNet, inner IPNet) ![]IPNet {
	if inner.prefix < outer.prefix || inner.network_ & outer.mask != outer.network_ {
		return error('net: ${inner.network()}/${inner.prefix} is not inside ${outer.network()}/${outer.prefix}')
	}
	mut out := []IPNet{}
	inner_start := u64(inner.network_)
	inner_end := u64(inner.broadcast_)
	if u64(outer.network_) < inner_start {
		hi := u32(inner_start - 1)
		out << IPNet{hi, outer.prefix, outer.mask, outer.network_, hi}
	}
	if inner_end < u64(outer.broadcast_) {
		lo := u32(inner_end + 1)
		out << IPNet{lo, outer.prefix, outer.mask, lo, outer.broadcast_}
	}
	return out
}

// summarize merges overlapping or adjacent IPv4 CIDR blocks into the
// smallest set of blocks covering exactly the same addresses.
pub fn summarize(nets []IPNet) ![]IPNet {
	if nets.len == 0 {
		return []
	}
	mut sorted := nets.clone()
	sorted.sort(|a, b| if a.network_ != b.network_ {
		a.network_ < b.network_
	} else {
		a.prefix < b.prefix
	})
	mut out := []IPNet{}
	for net in sorted {
		if out.len == 0 {
			out << net
			continue
		}
		last := out[out.len - 1]
		if u64(net.network_) <= u64(last.broadcast_) {
			continue // contained in an already accumulated block
		}
		next_start := u64(last.broadcast_) + 1
		// Merge a pair of identical-size aligned siblings into one shorter prefix.
		if last.prefix > 0 && net.prefix == last.prefix && u64(net.network_) == next_start {
			parent_prefix := last.prefix - 1
			parent_mask := ipv4_mask(parent_prefix)
			if (last.network_ & parent_mask) == (net.network_ & parent_mask) {
				base := last.network_ & parent_mask
				out[out.len - 1] = IPNet{base, parent_prefix, parent_mask, base, base | ~parent_mask}
				continue
			}
		}
		if net.prefix == last.prefix && u64(net.network_) == next_start {
			out[out.len - 1] = IPNet{last.network_, last.prefix, last.mask, last.network_, net.broadcast_}
			continue
		}
		out << net
	}
	return out
}

// is_special_purpose reports whether ip falls in an IANA IPv4 or IPv6
// special-purpose address registry range (private, loopback, link-local,
// multicast, documentation, CGNAT, benchmarking, reserved, etc.).
pub fn is_special_purpose(ip string) bool {
	if is_ipv4(ip) {
		a := parse_ip(ip) or { return false }
		b0 := u8(a >> 24)
		b1 := u8(a >> 16)
		b2 := u8(a >> 8)
		if b0 == 0 || b0 == 10 || b0 == 127 || b0 >= 224 {
			return true // "this host", RFC 1918 private, loopback, multicast/reserved
		}
		if b0 == 100 && b1 >= 64 && b1 <= 127 {
			return true // CGNAT 100.64/10
		}
		if b0 == 169 && b1 == 254 {
			return true // link-local 169.254/16
		}
		if b0 == 172 && b1 >= 16 && b1 <= 31 {
			return true // RFC 1918 172.16/12
		}
		if b0 == 192 {
			if b1 == 0 || b1 == 2 || b1 == 168 {
				return true // IETF assignments, TEST-NET-1, RFC 1918 192.168/16
			}
			if b1 == 88 && b2 == 99 {
				return true // 6to4 relay anycast 192.88.99/24
			}
		}
		if b0 == 198 {
			if b1 == 18 || b1 == 19 {
				return true // benchmarking 198.18/15
			}
			if b1 == 51 && b2 == 100 {
				return true // TEST-NET-2 198.51.100/24
			}
		}
		if b0 == 203 && b1 == 0 && b2 == 113 {
			return true // TEST-NET-3 203.0.113/24
		}
		return false
	}
	if is_ipv6(ip) {
		bytes := parse_ipv6_to_bytes(ip) or { return false }
		b0 := bytes[0]
		b1 := bytes[1]
		if b0 == 0 && b1 == 0 {
			return true // ::/96 IPv4-compatible and ::/128 unspecified
		}
		if b0 == 0xfc || b0 == 0xfd {
			return true // fc00::/7 unique-local
		}
		if b0 == 0xfe && (b1 & 0xc0) == 0x80 {
			return true // fe80::/10 link-local
		}
		if b0 == 0xfe && (b1 & 0xc0) == 0xc0 {
			return true // fec0::/10 site-local (deprecated)
		}
		if b0 == 0xff {
			return true // ff00::/8 multicast
		}
		if b0 == 0x20 && b1 == 0x01 && bytes[2] == 0x0d && bytes[3] == 0xb8 {
			return true // 2001:db8::/32 documentation
		}
		if b0 == 0x20 && b1 == 0x01 && bytes[2] == 0x00 && bytes[3] == 0x00 {
			return true // 2001::/32 Teredo
		}
		if b0 == 0x20 && b1 == 0x02 && bytes[2] == 0x00 && bytes[3] == 0x00 {
			return true // 2002::/16 6to4
		}
		if b0 == 0x20 && b1 == 0x01 && bytes[2] == 0x00 && bytes[3] == 0x10 {
			return true // 2001:10::/28 ORCHID
		}
		if b0 == 0x20 && b1 == 0x01 && bytes[2] == 0x00 && bytes[3] == 0x02 {
			return true // benchmarking 2001:2::/48
		}
		if b0 == 0x20 && b1 == 0x01 && bytes[2] == 0x00 && bytes[3] == 0x03 {
			return true // AMT 2001:3::/32
		}
		if b0 == 0x20 && b1 == 0x01 && bytes[2] == 0x00 && bytes[3] == 0x04 {
			return true // AS112-v6 2001:4:112::/48
		}
		if b0 == 0x20 && b1 == 0x01 && bytes[2] == 0x00 && bytes[3] == 0x05 {
			return true // DRIP 2001:5::/32
		}
		if b0 == 0x00 && b1 == 0x64 && bytes[2] == 0xff && bytes[3] == 0x9b {
			return true // 64:ff9b::/96 NAT64
		}
		return false
	}
	return false
}
