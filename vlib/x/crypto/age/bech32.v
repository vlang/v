// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module age

// bech32_charset is the data character set defined by BIP173.
const bech32_charset = 'qpzry9x8gf2tvdw0s3jn54khce6mua7l'

// bech32_hrp_recipient is the human-readable part of X25519 recipient strings.
const bech32_hrp_recipient = 'age'

// bech32_hrp_identity is the human-readable part of X25519 identity strings.
const bech32_hrp_identity = 'age-secret-key-'

// bech32_polymod computes the BIP173 checksum polynomial over values.
fn bech32_polymod(values []u8) u32 {
	mut chk := u32(1)
	for v in values {
		b := chk >> 25
		chk = ((chk & 0x1ffffff) << 5) ^ u32(v)
		if (b & 1) != 0 {
			chk ^= u32(0x3b6a57b2)
		}
		if (b & 2) != 0 {
			chk ^= u32(0x26508e6d)
		}
		if (b & 4) != 0 {
			chk ^= u32(0x1ea119fa)
		}
		if (b & 8) != 0 {
			chk ^= u32(0x3d4233dd)
		}
		if (b & 16) != 0 {
			chk ^= u32(0x2a1462b3)
		}
	}
	return chk
}

// bech32_hrp_expand expands the human-readable part for checksum computation.
fn bech32_hrp_expand(hrp string) []u8 {
	mut out := []u8{cap: hrp.len * 2 + 1}
	for c in hrp {
		out << c >> 5
	}
	out << u8(0)
	for c in hrp {
		out << c & 31
	}
	return out
}

// bech32_checksum returns the six checksum values for hrp and data.
fn bech32_checksum(hrp string, data []u8) []u8 {
	mut values := bech32_hrp_expand(hrp)
	values << data
	values << []u8{len: 6}
	polymod := bech32_polymod(values) ^ u32(1)
	mut out := []u8{len: 6}
	for i in 0 .. 6 {
		out[i] = u8((polymod >> u32(5 * (5 - i))) & 31)
	}
	return out
}

// bech32_encode encodes 5-bit data values with the given human-readable part.
fn bech32_encode(hrp string, data []u8) string {
	mut out := hrp + '1'
	checksum := bech32_checksum(hrp, data)
	for value in data {
		out += bech32_charset[value].ascii_str()
	}
	for value in checksum {
		out += bech32_charset[value].ascii_str()
	}
	return out
}

// bech32_decode decodes a bech32 string into its human-readable part and
// 5-bit data values, validating the checksum and character set.
fn bech32_decode(s string) !(string, []u8) {
	if s.len < 8 {
		return error('invalid bech32 string: too short')
	}
	lower := s.to_lower()
	if s != lower && s != s.to_upper() {
		return error('invalid bech32 string: mixed case')
	}
	for c in lower {
		if c < 33 || c > 126 {
			return error('invalid bech32 string: character out of range')
		}
	}
	mut sep := -1
	for i, c in lower {
		if c == `1` {
			sep = i
		}
	}
	if sep < 1 || sep + 7 > lower.len {
		return error('invalid bech32 string: bad separator position')
	}
	hrp := lower[..sep]
	mut data := []u8{cap: lower.len - sep - 1}
	for c in lower[sep + 1..] {
		mut value := -1
		for i, charset_char in bech32_charset {
			if c == charset_char {
				value = i
				break
			}
		}
		if value < 0 {
			return error('invalid bech32 string: unknown data character')
		}
		data << u8(value)
	}
	mut values := bech32_hrp_expand(hrp)
	values << data
	if bech32_polymod(values) != 1 {
		return error('invalid bech32 string: checksum mismatch')
	}
	return hrp, data[..data.len - 6]
}

// convert_bits regroups data from from_bits-wide values into to_bits-wide
// values. When pad is false, leftover bits must be zero.
fn convert_bits(data []u8, from int, to int, pad bool) ![]u8 {
	mut acc := u32(0)
	mut bits := 0
	mut out := []u8{}
	maxv := (u32(1) << u32(to)) - 1
	for value in data {
		v := u32(value)
		if (v >> u32(from)) != 0 {
			return error('invalid data range')
		}
		acc = (acc << u32(from)) | v
		bits += from
		for bits >= to {
			bits -= to
			out << u8((acc >> u32(bits)) & maxv)
		}
	}
	if pad {
		if bits > 0 {
			out << u8((acc << u32(to - bits)) & maxv)
		}
	} else if bits >= from || ((acc << u32(to - bits)) & maxv) != 0 {
		return error('invalid padding')
	}
	return out
}
