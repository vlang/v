module ttf

// Later records still win, but only previously decoded names owned by this
// read may be freed. Borrowed records and preexisting caller strings survive.
fn test_read_name_table_replaced_unicode_ownership() {
	old_family := 'prior'.clone()
	mut tf := TTF_File{
		font_family: old_family
		buf:         [u8(0), 0, 0, 11, 0, 138, 0, 3, 0, 0, 0, 0, 0, 1, 0, 2, 0, 0, 0, 3, 0, 0,
			0, 0, 0, 1, 0, 2, 0, 2, 0, 3, 0, 0, 0, 0, 0, 2, 0, 2, 0, 4, 0, 1, 0, 0, 0, 0, 0, 2,
			0, 1, 0, 6, 0, 1, 0, 0, 0, 0, 0, 4, 0, 1, 0, 7, 0, 0, 0, 0, 0, 0, 0, 4, 0, 2, 0, 8,
			0, 3, 0, 0, 0, 0, 0, 4, 0, 2, 0, 10, 0, 1, 0, 0, 0, 0, 0, 6, 0, 1, 0, 12, 0, 1, 0,
			0, 0, 0, 0, 6, 0, 1, 0, 13, 0, 3, 0, 0, 0, 0, 0, 6, 0, 2, 0, 14, 0, 1, 0, 0, 0, 0,
			0, 6, 0, 1, 0, 16, 0, 65, 0, 66, 0, 67, 68, 69, 0, 70, 0, 73, 71, 72, 0, 74, 75]
	}
	tf.tables['name'] = Offset_Table{}
	defer {
		unsafe {
			tf.font_family.free()
			tf.full_name.free()
			old_family.free()
			tf.tables.free()
			tf.glyph_cache.free()
			tf.cmaps.free()
			tf.kern.free()
			tf.panose_array.free()
			tf.buf.free()
		}
	}
	tf.read_name_table()
	assert tf.font_family == 'B'
	assert tf.font_sub_family == 'D'
	assert tf.full_name == 'I'
	assert tf.postscript_name == 'K'
	assert old_family == 'prior'
	assert tf.pos == 138
	assert tf.buf[145] == 69
	assert tf.buf[154] == 75
}
