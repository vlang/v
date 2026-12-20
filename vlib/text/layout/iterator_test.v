module layout

import text.shape

// Quad iteration pins: the advance box and uv of each glyph, with exact
// arithmetic rather than a tolerance because every expected value is the same
// expression the code evaluates.

// iter_glyph is one placed glyph with the fields advance_quads reads.
fn iter_glyph(cluster int, x f64, advance f64, is_mark bool) shape.Glyph {
	return shape.Glyph{
		gid:     u16(cluster + 1)
		cluster: cluster
		x:       x
		advance: advance
		is_mark: is_mark
	}
}

// iter_line is two glyphs, one wide, on a line 8 above and 2 below the
// baseline.
fn iter_line() Line {
	return Line{
		glyphs:  [iter_glyph(0, 0, 10, false), iter_glyph(1, 10, 20, true)]
		width:   30
		ascent:  8
		descent: 2
	}
}

fn test_advance_quads_top_left() {
	quads := advance_quads(iter_line(), 100, 50, .top_left)
	assert quads.len == 2
	assert quads[0].cluster == 0
	assert quads[0].x0 == 0
	assert quads[0].x1 == 10
	assert quads[0].y0 == -8
	assert quads[0].y1 == 2
	assert quads[0].s0 == 0.0
	assert quads[0].s1 == 10.0 / 100.0
	assert quads[0].t0 == -8.0 / 50.0
	assert quads[0].t1 == 2.0 / 50.0
	assert !quads[0].is_mark
	assert quads[1].cluster == 1
	assert quads[1].x0 == 10
	assert quads[1].x1 == 30
	assert quads[1].s0 == 10.0 / 100.0
	assert quads[1].s1 == 30.0 / 100.0
	assert quads[1].is_mark
}

fn test_advance_quads_bottom_left_flips_y() {
	quads := advance_quads(iter_line(), 100, 50, .bottom_left)
	assert quads[0].y0 == -2
	assert quads[0].y1 == 8
	assert quads[0].t0 == -2.0 / 50.0
	assert quads[0].t1 == 8.0 / 50.0
}

fn test_advance_quads_zero_atlas_is_one() {
	// A zero or negative atlas dimension divides by one rather than by zero.
	quads := advance_quads(iter_line(), 0, 0, .top_left)
	assert quads[0].s1 == 10
	assert quads[0].t0 == -8
	negative := advance_quads(iter_line(), -5, -5, .top_left)
	assert negative[0].s1 == 10
}

fn test_advance_quads_empty_line() {
	assert advance_quads(Line{}, 100, 100, .top_left).len == 0
}

fn test_line_ink_box() {
	x0, y0, x1, y1 := line_ink_box(iter_line())
	assert x0 == 0
	assert y0 == -8
	assert x1 == 30
	assert y1 == 2
}
