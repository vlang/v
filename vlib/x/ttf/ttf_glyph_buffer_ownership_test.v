module ttf

fn test_read_simple_glyph_reserves_known_output_lengths() {
	// Three contours and five points using one repeated short-delta flag.
	mut tf := TTF_File{
		buf: [u8(0), 0, 0, 2, 0, 4, 0, 0, 0x3f, 4, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
	}
	mut glyph := Glyph{
		number_of_contours: 3
	}
	defer {
		unsafe {
			glyph.contour_ends.free()
			glyph.points.free()
			glyph.components.free()
			tf.tables.free()
			tf.glyph_cache.free()
			tf.cmaps.free()
			tf.kern.free()
			tf.panose_array.free()
			tf.buf.free()
		}
	}
	tf.read_simple_glyph(mut glyph)
	assert glyph.valid_glyph
	assert glyph.contour_ends.len == 3
	assert glyph.contour_ends[0] == 0
	assert glyph.contour_ends[1] == 2
	assert glyph.contour_ends[2] == 4
	assert glyph.points.len == 5
	assert glyph.points[0] == Point{1, 6, true}
	assert glyph.points[1] == Point{3, 13, true}
	assert glyph.points[2] == Point{6, 21, true}
	assert glyph.points[3] == Point{10, 30, true}
	assert glyph.points[4] == Point{15, 40, true}
	assert tf.pos == 20
}
