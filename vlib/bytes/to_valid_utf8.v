module bytes

import encoding.utf8

// to_valid_utf8 returns a copy of b with each run of invalid UTF-8 byte
// sequences replaced by replacement, which may be empty.
// It mirrors Go's bytes.ToValidUTF8: a contiguous run of bytes that does
// not decode to valid UTF-8 yields a single copy of replacement.
pub fn to_valid_utf8(b []u8, replacement []u8) []u8 {
	s := b.bytestr()
	if utf8.validate_str(s) {
		return b.clone()
	}
	mut out := []u8{cap: b.len}
	mut i := 0
	mut in_invalid_run := false
	for i < s.len {
		r, size := utf8.decode_rune_at(s, i)
		if size == 0 {
			break
		}
		if r == rune(0xfffd) && size == 1 {
			// malformed byte: emit the replacement once per contiguous
			// invalid run, consume one byte
			if !in_invalid_run {
				out << replacement
				in_invalid_run = true
			}
			i += 1
		} else {
			for j in 0 .. size {
				out << b[i + j]
			}
			i += size
			in_invalid_run = false
		}
	}
	return out
}
