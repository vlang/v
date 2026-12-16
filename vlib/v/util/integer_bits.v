module util

// integer_bits parses a signed V literal without using the host integer width.
// The result is a little-endian sequence of 64-bit limbs with unused bits cleared.
// Reject out-of-range magnitudes before taking the two's complement.
pub fn integer_bits(text string, width int, signed bool) ?[]u64 {
	if width < 1 || width > 65535 || text.len == 0 { return none }
	negative := text[0] == `-`
	mut start := if negative || text[0] == `+` { 1 } else { 0 }
	mut base := u64(10)
	if start + 1 < text.len && text[start] == `0` {
		base = match text[start + 1] {
			`x`, `X` { u64(16) }
			`b`, `B` { u64(2) }
			`o`, `O` { u64(8) }
			else { u64(10) }
		}
		if base != 10 { start += 2 }
	}
	mut limbs := []u64{len: (width + 63) / 64}
	mut used := 1
	mut any := false
	for i in start .. text.len {
		ch := text[i]
		if ch == `_` { continue }
		mut carry := if ch >= `0` && ch <= `9` {
			u64(ch - `0`)
		} else if ch >= `a` && ch <= `f` {
			u64(ch - `a`) + 10
		} else if ch >= `A` && ch <= `F` {
			u64(ch - `A`) + 10
		} else {
			return none
		}
		if carry >= base { return none }
		any = true
		// Split the multiply so the bootstrap compiler never needs an integer wider than u64.
		for j in 0 .. used {
			lo := (limbs[j] & 0xffffffff) * base + carry
			hi := (limbs[j] >> 32) * base + (lo >> 32)
			limbs[j] = (hi << 32) | (lo & 0xffffffff)
			carry = hi >> 32
		}
		if carry != 0 {
			if used == limbs.len { return none }
			limbs[used] = carry
			used++
		}
	}
	if !any { return none }
	top := limbs.len - 1
	mask := ~u64(0) >> (63 - ((width - 1) & 63))
	sign := u64(1) << ((width - 1) & 63)
	if limbs[top] > mask { return none }
	if signed && limbs[top] >= sign {
		if !negative || limbs[top] != sign { return none }
		for i in 0 .. top {
			if limbs[i] != 0 { return none }
		}
	}
	if negative {
		mut carry := u64(1)
		for j in 0 .. limbs.len {
			limbs[j] = ~limbs[j] + carry
			if limbs[j] != 0 { carry = 0 }
		}
		limbs[top] &= mask
	}
	return limbs
}
