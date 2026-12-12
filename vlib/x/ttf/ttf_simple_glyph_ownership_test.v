module ttf

fn test_read_simple_glyph_releases_temporary_flags() {
	// Three points share one repeated flag, with positive short x/y deltas.
	mut tf := TTF_File{
		buf: [u8(0), 2, 0, 0, 0x3f, 2, 1, 2, 3, 4, 5, 6]
	}
	mut glyph := Glyph{
		number_of_contours: 1
		contour_ends:       []u16{cap: 1}
		points:             []Point{cap: 3}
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
	assert glyph.contour_ends.len == 1
	assert glyph.contour_ends[0] == 2
	assert glyph.points.len == 3
	assert glyph.points[0] == Point{1, 4, true}
	assert glyph.points[1] == Point{3, 9, true}
	assert glyph.points[2] == Point{6, 15, true}
	assert tf.pos == 12
}
