module ttf

fn test_cmap_segment_reader_reserves_intermediate_storage() {
	// Five format-4 segments, each with a zero range offset and a delta of 1.
	mut tf := TTF_File{
		buf: [u8(0), 10, 0, 0, 0, 0, 0, 0, 0, 65, 0, 66, 0, 67, 0, 68, 255, 255, 0, 0, 0, 65, 0,
			66, 0, 67, 0, 68, 255, 255, 0, 1, 0, 1, 0, 1, 0, 1, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0,
			0]
	}
	mut cmap := TrueTypeCmap{}
	defer {
		unsafe {
			cmap.cache.free()
			cmap.segments.free()
			cmap.arr.free()
			tf.buf.free()
			tf.panose_array.free()
			tf.tables.free()
			tf.glyph_cache.free()
			tf.cmaps.free()
			tf.kern.free()
		}
	}
	cmap.init_4(mut tf)
	assert cmap.format == 4
	assert cmap.segments.len == 5
	assert tf.pos == tf.buf.len
	assert cmap.map_4(65, mut tf) == 66
	assert cmap.map_4(68, mut tf) == 69
	assert cmap.map_4(70, mut tf) == 0
	assert cmap.map_4(65, mut tf) == 66
	assert tf.pos == tf.buf.len
}
