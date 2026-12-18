module strings

import simd

// split_after splits s at every occurrence of sep, keeping sep at the end of
// each piece (Go's strings.SplitAfter). The final piece has no separator.
// An empty sep returns [s] (Go splits per UTF-8 sequence there; vlib keeps
// the simple, documented behavior).
pub fn split_after(s string, sep string) []string {
	if sep == '' {
		return [s]
	}
	mut out := []string{}
	mut rest := s
	for {
		if i := rest.index(sep) {
			out << rest[..i + sep.len]
			rest = rest[i + sep.len..]
		} else {
			out << rest
			break
		}
	}
	return out
}

// equal_fold reports whether a and b are equal under ASCII case folding
// (Go's strings.EqualFold, ASCII subset). Non-ASCII bytes compare exactly,
// so it is allocation-free unlike a.to_lower() == b.to_lower().
pub fn equal_fold(a string, b string) bool {
	if a.len != b.len {
		return false
	}
	mut i := 0
	$if prod && !tinyc && !msvc && !native {
		// SIMD fast path: fold both operands to lowercase 16 bytes at a time and
		// compare the folded vectors. The unoptimized C output and the scalar
		// backends are faster with the plain loop below, so they keep it.
		ab := unsafe { a.str.vbytes(a.len) }
		bb := unsafe { b.str.vbytes(b.len) }
		upper_a := simd.splat_u8x16(`A`)
		upper_z := simd.splat_u8x16(`Z`)
		lower_bit := simd.splat_u8x16(32)
		zero := simd.splat_u8x16(0)
		for ; i + 16 <= a.len; i += 16 {
			va := simd.load_u8x16_at(ab, i)
			vb := simd.load_u8x16_at(bb, i)
			fa := simd.select_u8x16(va.ge(upper_a).and(va.le(upper_z)), va + lower_bit, va)
			fb := simd.select_u8x16(vb.ge(upper_a).and(vb.le(upper_z)), vb + lower_bit, vb)
			// A mask reduction per block is scalar V code and much slower than
			// comparing the folded vectors byte for byte.
			if fa.xor(fb) != zero {
				return false
			}
		}
	}
	for ; i < a.len; i++ {
		mut ca := a[i]
		mut cb := b[i]
		if ca == cb {
			continue
		}
		if ca >= `A` && ca <= `Z` {
			ca += 32
		}
		if cb >= `A` && cb <= `Z` {
			cb += 32
		}
		if ca != cb {
			return false
		}
	}
	return true
}

// last_index_any returns the byte index of the last occurrence in s of any
// byte of chars, or -1 if there is none.
@[direct_array_access]
pub fn last_index_any(s string, chars string) int {
	if chars.len == 0 || s.len == 0 {
		return -1
	}
	if chars.len == 1 {
		return s.last_index_u8(chars[0])
	}
	// Short inputs are cheaper to scan directly than to build a lookup table.
	if s.len < chars.len / 4 {
		for i := s.len - 1; i >= 0; i-- {
			if chars.index_u8(s[i]) >= 0 {
				return i
			}
		}
		return -1
	}
	// Avoid table setup when the last byte already matches.
	if chars.index_u8(s[s.len - 1]) >= 0 {
		return s.len - 1
	}
	mut byte_set := [256]bool{}
	for i in 0 .. chars.len {
		byte_set[chars[i]] = true
	}
	for i := s.len - 1; i >= 0; i-- {
		if byte_set[s[i]] {
			return i
		}
	}
	return -1
}

// contains_rune reports whether s contains the rune r anywhere.
pub fn contains_rune(s string, r rune) bool {
	for c in s.runes() {
		if c == r {
			return true
		}
	}
	return false
}

// fields_func splits s at each run of code points c satisfying f(c), returning
// a slice of substrings of s. Mirrors Go's strings.FieldsFunc.
pub fn fields_func(s string, f fn (rune) bool) []string {
	mut out := []string{}
	mut start := -1
	mut i := 0
	for i < s.len {
		r, size := decode_rune_at(s, i)
		if size == 0 {
			break
		}
		if f(r) {
			if start >= 0 {
				out << s[start..i]
				start = -1
			}
		} else {
			if start < 0 {
				start = i
			}
		}
		i += size
	}
	if start >= 0 {
		out << s[start..]
	}
	return out
}

// count_rune counts occurrences of r in s.
pub fn count_rune(s string, r rune) int {
	mut n := 0
	for _, c in s.runes() {
		if c == r {
			n++
		}
	}
	return n
}

// index_rune returns the byte index of the first occurrence of r in s, or -1.
pub fn index_rune(s string, r rune) int {
	mut idx := 0
	for idx < s.len {
		c, size := decode_rune_at(s, idx)
		if size == 0 {
			break
		}
		if c == r {
			return idx
		}
		idx += size
	}
	return -1
}

// last_index_rune returns the byte index of the last occurrence of r in s, or -1.
pub fn last_index_rune(s string, r rune) int {
	mut idx := 0
	mut found := -1
	for idx < s.len {
		c, size := decode_rune_at(s, idx)
		if size == 0 {
			break
		}
		if c == r {
			found = idx
		}
		idx += size
	}
	return found
}

// to_valid_utf8 returns a copy of s with each run of invalid UTF-8 bytes
// replaced by replacement, keeping valid sequences intact. Like Go's
// strings.ToValidUTF8, consecutive invalid bytes produce one replacement.
pub fn to_valid_utf8(s string, replacement string) string {
	mut first_invalid := 0
	for first_invalid < s.len {
		r, size := decode_rune_at(s, first_invalid)
		if r == rune(0xfffd) && size == 1 {
			break
		}
		first_invalid += size
	}
	if first_invalid >= s.len {
		return s
	}
	mut out := []u8{cap: s.len}
	out << s[..first_invalid].bytes()
	mut i := first_invalid
	mut in_invalid_run := false
	for i < s.len {
		r, size := decode_rune_at(s, i)
		if size == 0 {
			break
		}
		if r == rune(0xfffd) && size == 1 {
			// malformed byte: emit one replacement per run, consume one byte
			if !in_invalid_run {
				out << replacement.bytes()
				in_invalid_run = true
			}
			i += 1
		} else {
			for j in 0 .. size {
				out << s[i + j]
			}
			in_invalid_run = false
			i += size
		}
	}
	return out.bytestr()
}

// decode_rune_at decodes the UTF-8 sequence at s[index]. A valid sequence
// returns its rune and size (1 to 4); an invalid or truncated sequence returns
// U+FFFD with size 1; an index outside s returns size 0. It mirrors
// encoding.utf8.decode_rune_at, so strings does not depend on that module.
@[direct_array_access]
fn decode_rune_at(s string, index int) (rune, int) {
	if index < 0 || index >= s.len {
		return rune(0xfffd), 0
	}
	b0 := s[index]
	if b0 < 0x80 {
		return rune(b0), 1
	}
	if b0 < 0xc2 {
		return rune(0xfffd), 1
	}
	ch_len := if b0 < 0xe0 {
		2
	} else if b0 < 0xf0 {
		3
	} else if b0 < 0xf5 {
		4
	} else {
		return rune(0xfffd), 1
	}
	if ch_len > s.len - index {
		return rune(0xfffd), 1
	}
	b1 := s[index + 1]
	if b1 & 0xc0 != 0x80 {
		return rune(0xfffd), 1
	}
	if ch_len == 2 {
		return ((rune(b0) & 0x1f) << 6) | (rune(b1) & 0x3f), 2
	}
	if (b0 == 0xe0 && b1 < 0xa0) || (b0 == 0xed && b1 >= 0xa0) {
		return rune(0xfffd), 1
	}
	b2 := s[index + 2]
	if b2 & 0xc0 != 0x80 {
		return rune(0xfffd), 1
	}
	if ch_len == 3 {
		return ((rune(b0) & 0x0f) << 12) | ((rune(b1) & 0x3f) << 6) | (rune(b2) & 0x3f), 3
	}
	if (b0 == 0xf0 && b1 < 0x90) || (b0 == 0xf4 && b1 > 0x8f) {
		return rune(0xfffd), 1
	}
	b3 := s[index + 3]
	if b3 & 0xc0 != 0x80 {
		return rune(0xfffd), 1
	}
	return ((rune(b0) & 0x07) << 18) | ((rune(b1) & 0x3f) << 12) | ((rune(b2) & 0x3f) << 6) | (rune(b3) & 0x3f), 4
}
