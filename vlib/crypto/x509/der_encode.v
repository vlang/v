module x509

import time

// DER encoding helpers shared by the CSR and certificate builders. The
// parsing side (x509.v) already defines the tags it reads.

const tag_boolean = 0x01
const tag_null = 0x05
const tag_ipaddress = 0x87

// Subject attribute OIDs beyond the ones x509.v already exposes.
pub const oid_country = '2.5.4.6'
pub const oid_locality = '2.5.4.7'
pub const oid_state = '2.5.4.8'
pub const oid_organizational_unit = '2.5.4.11'

const oid_extension_request = '1.2.840.113549.1.9.14'
const oid_ed25519 = '1.3.101.112'
const oid_ec_public_key = '1.2.840.10045.2.1'
const oid_secp256r1 = '1.2.840.10045.3.1.7'
const oid_ecdsa_with_sha256 = '1.2.840.10045.4.3.2'
const oid_rsa_encryption = '1.2.840.113549.1.1.1'
const oid_sha256_with_rsa = '1.2.840.113549.1.1.11'
const oid_basic_constraints = '2.5.29.19'

// NameAttribute is one AttributeTypeAndValue of a subject distinguished name.
struct NameAttribute {
	oid   string
	value string
	tag   u8
}

// encode_length returns the definite DER length of n content bytes.
fn encode_length(n int) []u8 {
	if n < 0x80 {
		return [u8(n)]
	}
	mut digits := []u8{}
	mut value := n
	for value > 0 {
		digits << u8(value & 0xff)
		value >>= 8
	}
	digits.reverse_in_place()
	mut out := [u8(0x80 | digits.len)]
	out << digits
	return out
}

// encode_tlv wraps body in a DER tag-length-value.
fn encode_tlv(tag u8, body []u8) []u8 {
	mut out := [tag]
	out << encode_length(body.len)
	out << body
	return out
}

fn concat_bytes(parts [][]u8) []u8 {
	mut out := []u8{}
	for part in parts {
		out << part
	}
	return out
}

fn encode_sequence(parts [][]u8) []u8 {
	return encode_tlv(tag_seq, concat_bytes(parts))
}

fn encode_set(parts [][]u8) []u8 {
	return encode_tlv(tag_set, concat_bytes(parts))
}

// encode_integer encodes a non-negative big-endian value as a DER INTEGER.
fn encode_integer(value []u8) []u8 {
	mut start := 0
	for start < value.len && value[start] == 0 {
		start++
	}
	mut body := value[start..].clone()
	if body.len == 0 {
		body = [u8(0)]
	} else if body[0] & 0x80 != 0 {
		body.prepend(u8(0))
	}
	return encode_tlv(tag_integer, body)
}

fn encode_boolean(value bool) []u8 {
	byte := if value { u8(0xff) } else { u8(0) }
	return encode_tlv(tag_boolean, [byte])
}

fn encode_bit_string(data []u8) []u8 {
	mut body := [u8(0)]
	body << data
	return encode_tlv(tag_bitstring, body)
}

fn encode_octet_string(data []u8) []u8 {
	return encode_tlv(tag_octet_string, data)
}

// encode_oid encodes a dotted numeric OID (at least two arcs).
fn encode_oid(oid string) ![]u8 {
	parts := oid.split('.')
	if parts.len < 2 {
		return error('x509: OID `${oid}` has fewer than two arcs')
	}
	mut arcs := []u64{cap: parts.len}
	for part in parts {
		if part.len == 0 || part.len > 20 {
			return error('x509: invalid OID arc `${part}`')
		}
		mut value := u64(0)
		for c in part.bytes() {
			if c < `0` || c > `9` {
				return error('x509: invalid OID arc `${part}`')
			}
			if value > (u64(0xffffffffffffffff) - u64(c - `0`)) / 10 {
				return error('x509: OID arc overflow')
			}
			value = value * 10 + u64(c - `0`)
		}
		arcs << value
	}
	if arcs[0] > 2 {
		return error('x509: invalid first OID arc')
	}
	if arcs[0] < 2 && arcs[1] >= 40 {
		return error('x509: invalid second OID arc')
	}
	mut values := []u64{cap: arcs.len}
	values << arcs[0] * 40 + arcs[1]
	values << arcs[2..]
	mut body := []u8{}
	for value in values {
		mut encoded := []u8{}
		mut rest := value
		encoded << u8(rest & 0x7f)
		rest >>= 7
		for rest > 0 {
			encoded << u8(0x80 | (rest & 0x7f))
			rest >>= 7
		}
		encoded.reverse_in_place()
		body << encoded
	}
	return encode_tlv(tag_oid, body)
}

// encode_name encodes an ordered attribute list as an X.509 Name.
fn encode_name(attributes []NameAttribute) ![]u8 {
	mut rdns := [][]u8{cap: attributes.len}
	for attribute in attributes {
		value := encode_tlv(attribute.tag, attribute.value.bytes())
		atv := encode_sequence([encode_oid(attribute.oid)!, value])
		rdns << encode_tlv(tag_set, atv)
	}
	return encode_tlv(tag_seq, concat_bytes(rdns))
}

fn encode_algorithm_identifier(oid string, parameters []u8) ![]u8 {
	mut parts := [][]u8{}
	parts << encode_oid(oid)!
	if parameters.len > 0 {
		parts << parameters
	}
	return encode_sequence(parts)
}

fn encode_extension(oid string, critical bool, value []u8) ![]u8 {
	mut parts := [][]u8{}
	parts << encode_oid(oid)!
	if critical {
		parts << encode_boolean(true)
	}
	parts << encode_octet_string(value)
	return encode_sequence(parts)
}

fn pad2(n int) string {
	return if n < 10 { '0${n}' } else { '${n}' }
}

fn pad4(n int) string {
	mut s := '${n}'
	for s.len < 4 {
		s = '0' + s
	}
	return s
}

// encode_time writes UTCTime for 1950..2049 and GeneralizedTime otherwise,
// both in the exact Zulu shape parse_time accepts. Local times are converted
// to UTC first, since X.509 validity times are UTC.
fn encode_time(t time.Time) []u8 {
	utc := t.local_to_utc()
	if utc.year >= 1950 && utc.year <= 2049 {
		text := '${pad2(utc.year % 100)}${pad2(utc.month)}${pad2(utc.day)}${pad2(utc.hour)}${pad2(utc.minute)}${pad2(utc.second)}Z'
		return encode_tlv(tag_utctime, text.bytes())
	}
	text := '${pad4(utc.year)}${pad2(utc.month)}${pad2(utc.day)}${pad2(utc.hour)}${pad2(utc.minute)}${pad2(utc.second)}Z'
	return encode_tlv(tag_gentime, text.bytes())
}

// ip_to_bytes parses an IPv4 or IPv6 literal into its 4- or 16-byte form.
fn ip_to_bytes(address string) ![]u8 {
	if address.contains(':') {
		return ipv6_to_bytes(address)
	}
	return ipv4_to_bytes(address)
}

fn ipv4_to_bytes(address string) ![]u8 {
	parts := address.split('.')
	if parts.len != 4 {
		return error('x509: invalid IPv4 address `${address}`')
	}
	mut out := []u8{cap: 4}
	for part in parts {
		if part.len == 0 || part.len > 3 {
			return error('x509: invalid IPv4 address `${address}`')
		}
		mut value := 0
		for c in part.bytes() {
			if c < `0` || c > `9` {
				return error('x509: invalid IPv4 address `${address}`')
			}
			value = value * 10 + int(c - `0`)
		}
		if value > 255 {
			return error('x509: invalid IPv4 address `${address}`')
		}
		out << u8(value)
	}
	return out
}

// ipv6_to_bytes accepts full, "::"-compressed, and dotted-quad-tailed forms.
fn ipv6_to_bytes(address string) ![]u8 {
	if address.len == 0 || address.count('::') > 1 {
		return error('x509: invalid IPv6 address `${address}`')
	}
	double_index := address.index('::') or { -1 }
	head, tail := if double_index >= 0 {
		address[..double_index], address[double_index + 2..]
	} else {
		address, ''
	}
	mut head_groups := if head.len > 0 { head.split(':') } else { []string{} }
	mut tail_groups := if tail.len > 0 { tail.split(':') } else { []string{} }
	mut ipv4 := []u8{}
	tail_owns_last := double_index >= 0
	last_group := if tail_owns_last && tail_groups.len > 0 {
		tail_groups[tail_groups.len - 1]
	} else if !tail_owns_last && head_groups.len > 0 {
		head_groups[head_groups.len - 1]
	} else {
		''
	}
	if last_group.contains('.') {
		ipv4 = ipv4_to_bytes(last_group)!
		if tail_owns_last {
			tail_groups = tail_groups[..tail_groups.len - 1]
		} else {
			head_groups = head_groups[..head_groups.len - 1]
		}
	}
	mut words := []u16{}
	for group in head_groups {
		words << parse_ipv6_group(group)!
	}
	if double_index >= 0 {
		total := words.len + tail_groups.len + if ipv4.len == 4 { 2 } else { 0 }
		if total >= 8 {
			return error('x509: invalid IPv6 address `${address}`')
		}
		for _ in 0 .. 8 - total {
			words << u16(0)
		}
	}
	for group in tail_groups {
		words << parse_ipv6_group(group)!
	}
	if ipv4.len == 4 {
		words << (u16(ipv4[0]) << 8) | u16(ipv4[1])
		words << (u16(ipv4[2]) << 8) | u16(ipv4[3])
	}
	if words.len != 8 {
		return error('x509: invalid IPv6 address `${address}`')
	}
	mut out := []u8{cap: 16}
	for word in words {
		out << u8(word >> 8)
		out << u8(word & 0xff)
	}
	return out
}

fn parse_ipv6_group(group string) !u16 {
	if group.len == 0 || group.len > 4 {
		return error('x509: invalid IPv6 group `${group}`')
	}
	mut value := u16(0)
	for c in group.bytes() {
		digit := hex_digit(c) or { return error('x509: invalid IPv6 group `${group}`') }
		value = value << 4 | u16(digit)
	}
	return value
}

fn hex_digit(c u8) ?u8 {
	if c >= `0` && c <= `9` {
		return c - `0`
	}
	if c >= `a` && c <= `f` {
		return c - `a` + 10
	}
	if c >= `A` && c <= `F` {
		return c - `A` + 10
	}
	return none
}

// ip_from_bytes formats 4 or 16 address bytes as an IPv4 or RFC 5952 IPv6 literal.
fn ip_from_bytes(bytes []u8) !string {
	if bytes.len == 4 {
		return '${bytes[0]}.${bytes[1]}.${bytes[2]}.${bytes[3]}'
	}
	if bytes.len != 16 {
		return error('x509: invalid IP address length ${bytes.len}')
	}
	mut groups := [8]u16{}
	for i in 0 .. 8 {
		groups[i] = (u16(bytes[2 * i]) << 8) | u16(bytes[2 * i + 1])
	}
	// IPv4-mapped addresses use the dotted-quad tail (RFC 5952 section 5).
	if groups[0] == 0 && groups[1] == 0 && groups[2] == 0 && groups[3] == 0 && groups[4] == 0
		&& groups[5] == 0xffff {
		return '::ffff:${groups[6] >> 8}.${groups[6] & 0xff}.${groups[7] >> 8}.${groups[7] & 0xff}'
	}
	mut start := 0
	mut length := 0
	mut run_start := 0
	mut run_length := 0
	for i in 0 .. 8 {
		if groups[i] == 0 {
			if run_length == 0 {
				run_start = i
			}
			run_length++
			if run_length > length {
				length = run_length
				start = run_start
			}
		} else {
			run_length = 0
		}
	}
	mut parts := []string{cap: 8}
	for group in groups {
		parts << group.hex()
	}
	if length < 2 {
		return parts.join(':')
	}
	mut out := ''
	if start > 0 {
		out += parts[..start].join(':')
	}
	out += '::'
	end := start + length
	if end < 8 {
		out += parts[end..].join(':')
	}
	return out
}
