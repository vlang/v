module ttf

// Regression tests for untrusted TTF input: out-of-bounds name strings and
// self-referencing compound glyphs must not read past the buffer or overflow the stack.

fn sec_set_u16(mut buf []u8, pos int, val u16) {
	buf[pos] = u8(val >> 8)
	buf[pos + 1] = u8(val)
}

fn sec_set_u32(mut buf []u8, pos int, val u32) {
	buf[pos] = u8(val >> 24)
	buf[pos + 1] = u8(val >> 16)
	buf[pos + 2] = u8(val >> 8)
	buf[pos + 3] = u8(val)
}

fn sec_table_checksum(buf []u8, offset int, length int) u32 {
	mut sum := u32(0)
	for off := offset; off + 4 <= buf.len && off < offset + length; off += 4 {
		sum += (u32(buf[off]) << 24) | (u32(buf[off + 1]) << 16) | (u32(buf[off + 2]) << 8) | u32(buf[off + 3])
	}
	return sum
}

// A minimal font with a single `name` table whose two records point well past
// the end of the buffer with large lengths (one Mac/get_string, one Unicode/get_unicode_string).
fn sec_crafted_name_font() []u8 {
	mut buf := []u8{len: 60, init: 0}
	sec_set_u32(mut buf, 0, 0x0001_0000)
	sec_set_u16(mut buf, 4, 1) // num_tables
	sec_set_u16(mut buf, 6, 16) // search_range
	sec_set_u16(mut buf, 8, 0) // entry_selector
	sec_set_u16(mut buf, 10, 0) // range_shift
	buf[12] = 0x6e // 'n'
	buf[13] = 0x61 // 'a'
	buf[14] = 0x6d // 'm'
	buf[15] = 0x65 // 'e'
	sec_set_u32(mut buf, 20, 28) // table offset
	sec_set_u32(mut buf, 24, 32) // table length

	// name table at offset 28
	sec_set_u16(mut buf, 28, 0) // format
	sec_set_u16(mut buf, 30, 2) // count
	sec_set_u16(mut buf, 32, 30) // string_offset = 6 + 2 * 12
	// record 1: platform 1 (Mac) -> get_string / unsafe tos
	sec_set_u16(mut buf, 34, 1)
	sec_set_u16(mut buf, 36, 0)
	sec_set_u16(mut buf, 38, 0)
	sec_set_u16(mut buf, 40, 1) // name_id = font_family
	sec_set_u16(mut buf, 42, 0xffff) // length
	sec_set_u16(mut buf, 44, 0) // offset -> absolute pos 58
	// record 2: platform 3 (Unicode) -> get_unicode_string
	sec_set_u16(mut buf, 46, 3)
	sec_set_u16(mut buf, 48, 1)
	sec_set_u16(mut buf, 50, 0x0409)
	sec_set_u16(mut buf, 52, 4) // name_id = full_name
	sec_set_u16(mut buf, 54, 0xfffe) // length
	sec_set_u16(mut buf, 56, 0) // offset -> absolute pos 58

	sec_set_u32(mut buf, 16, sec_table_checksum(buf, 28, 32))
	return buf
}

fn test_crafted_name_table_out_of_bounds() {
	mut tf := TTF_File{
		buf: sec_crafted_name_font()
	}
	tf.read_offset_tables()
	tf.read_name_table()
	assert tf.font_family == ''
	// The Unicode string is truncated to the bytes actually left in the buffer.
	assert tf.full_name.len <= 2
	assert int(tf.pos) <= tf.buf.len
}

fn test_get_string_and_unicode_string_bounds() {
	mut tf := TTF_File{
		buf: [u8(0x41), 0x42]
	}
	tf.pos = 0
	assert tf.get_string(0xffff) == ''
	assert int(tf.pos) == 2
	tf.pos = 0
	assert tf.get_unicode_string(0xfffe).len <= 2
	assert int(tf.pos) <= tf.buf.len
}

fn test_cyclic_compound_glyph_no_stack_overflow() {
	mut buf := []u8{len: 128, init: 0}
	// long loca format: glyph 0 spans [0, 14) in the glyf table
	sec_set_u32(mut buf, 0, 0)
	sec_set_u32(mut buf, 4, 14)
	glyf_off := 16
	sec_set_u16(mut buf, glyf_off, 0xffff) // number_of_contours = -1 (compound)
	// x_min, y_min, x_max, y_max = 0
	sec_set_u16(mut buf, glyf_off + 10, 0) // flags: no more components
	sec_set_u16(mut buf, glyf_off + 12, 0) // glyph_index = 0 (self-reference)

	mut tf := TTF_File{
		buf:                 buf
		index_to_loc_format: 1
	}
	tf.tables['loca'] = Offset_Table{ offset: 0, length: 8 }
	tf.tables['glyf'] = Offset_Table{ offset: u32(glyf_off), length: 14 }
	g := tf.read_glyph(0)
	assert g.g_type == g_type_complex
	assert g.valid_glyph
}
