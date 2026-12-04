module ttf

// The first two records are ignored; only the Unicode family name is retained.
// The ignored Macintosh name borrows the font buffer, so freeing it would be invalid.
fn test_read_name_table_ignored_unicode_ownership() {
	mut tf := TTF_File{
		buf: [
			u8(0), 0, 0, 3, 0, 42,
			0, 3, 0, 1, 0, 0, 0, 0, 0, 2, 0, 0,
			0, 1, 0, 0, 0, 0, 0, 0, 0, 1, 0, 2,
			0, 3, 0, 1, 0, 0, 0, 1, 0, 2, 0, 3,
			0, 88, 89, 0, 65,
		]
	}
	tf.tables['name'] = Offset_Table{}
	defer {
		unsafe {
			tf.font_family.free()
			tf.tables.free()
			tf.glyph_cache.free()
			tf.cmaps.free()
			tf.kern.free()
			tf.panose_array.free()
			tf.buf.free()
		}
	}
	tf.read_name_table()
	assert tf.font_family == 'A'
	assert tf.font_sub_family == ''
	assert tf.full_name == ''
	assert tf.postscript_name == ''
	assert tf.pos == 42
	assert tf.buf[42] == 0
	assert tf.buf[43] == 88
	assert tf.buf[44] == 89
	assert tf.buf[45] == 0
	assert tf.buf[46] == 65
}
