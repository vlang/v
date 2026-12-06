module ttf

fn test_draw_text_block_releases_temporary_text() {
	// A font with only the space metric isolates text layout from glyph/cache allocations.
	mut tf := &TTF_File{
		buf:                     []u8{len: 132}
		num_of_long_hor_metrics: 33
		y_max:                   3
	}
	tf.buf[129] = 1
	tf.tables['hmtx'] = Offset_Table{ length: 132 }
	mut bmp := BitMap{ tf: tf }
	defer {
		unsafe {
			bmp.tr_matrix.free()
			bmp.ch_matrix.free()
			bmp.filler.free()
			tf.buf.free()
			tf.tables.free()
			tf.glyph_cache.free()
			tf.cmaps.free()
			tf.kern.free()
			tf.panose_array.free()
			free(tf)
		}
	}
	bmp.draw_text_block('    \n \r\n  ', Text_block{ x: 2, y: 1, w: 2, h: 30 })
	assert bmp.tr_matrix[6] == 2
	assert bmp.tr_matrix[7] == 13
	assert bmp.space_cw == 1
	bmp.draw_text_block('    ', Text_block{ x: 4, y: 1, w: 2, h: 30, cut_lines: false })
	assert bmp.tr_matrix[6] == 4
	assert bmp.tr_matrix[7] == 4
	assert bmp.space_cw == 1
}
