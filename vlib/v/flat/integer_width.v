module flat

// integer_width returns the bit width in a canonical fixed integer spelling.
// Zero indicates an unrelated identifier or an out-of-range spelling.
@[direct_array_access]
pub fn integer_width(name string) u16 {
	if name.len > 0 && name[0] == `$` { return integer_width(packed_element(name)) }
	if name.len < 2 || name.len > 6 || name[0] !in [`u`, `i`] || name[1] == `0` { return 0 }
	mut n := 0
	for i in 1 .. name.len {
		if name[i] < `0` || name[i] > `9` { return 0 }
		n = n * 10 + int(name[i] - `0`)
	}
	return if n > 65535 { u16(0) } else { u16(n) }
}

// is_custom_integer_name keeps the existing builtin classification for standard integers.
@[inline]
pub fn is_custom_integer_name(name string) bool {
	return name.len >= 2 && name[0] in [`i`, `u`]
		&& integer_width(name) !in [u16(0), 8, 16, 32, 64, 128]
}

// packed_element returns the underlying fixed integer of a $packed type.
pub fn packed_element(text string) string {
	if text.len < 11 || text[0] != `$` || !text.starts_with(r'$packed(') || text[text.len - 1] != `)` {
		return ''
	}
	inner := text[8..text.len - 1]
	return if inner[0] == `[` { inner.all_after(']') } else { inner }
}
