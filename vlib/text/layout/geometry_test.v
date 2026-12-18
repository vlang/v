module layout

import text.shape

// Geometry pins on hand-built lines: a Line built outside the pipeline carries
// just glyphs, advances, clusters, run flags and the line box, which is the
// documented contract the geometry calls read.

// geo_glyph is one placed glyph with only the fields geometry reads set.
fn geo_glyph(cluster int, x f64, advance f64) shape.Glyph {
	return shape.Glyph{
		gid:     u16(cluster + 1)
		cluster: cluster
		x:       x
		advance: advance
	}
}

// geo_rtl_glyph is geo_glyph in a right-to-left run.
fn geo_rtl_glyph(cluster int, x f64, advance f64) shape.Glyph {
	mut g := geo_glyph(cluster, x, advance)
	g.rtl = true
	return g
}

// geo_mark is a zero-advance mark at its base's position.
fn geo_mark(cluster int, x f64) shape.Glyph {
	mut g := geo_glyph(cluster, x, 0)
	g.is_mark = true
	return g
}

// geo_vertical_glyph is one glyph in a column: the axis geometry reads is y.
fn geo_vertical_glyph(cluster int, y f64, advance f64) shape.Glyph {
	return shape.Glyph{
		gid:     u16(cluster + 1)
		cluster: cluster
		y:       y
		advance: advance
	}
}

// geo_line builds the three-letter left-to-right line every basic pin uses.
fn geo_line() Line {
	return Line{
		glyphs:  [geo_glyph(0, 0, 10), geo_glyph(1, 10, 10), geo_glyph(2, 20, 10)]
		width:   30
		ascent:  8
		descent: 2
	}
}

// geo_vertical_line is the same glyphs running down a column.
fn geo_vertical_line() Line {
	return Line{
		glyphs:   [geo_vertical_glyph(0, 0, 10), geo_vertical_glyph(1, 10, 10),
			geo_vertical_glyph(2, 20, 10)]
		width:    5
		ascent:   8
		descent:  2
		vertical: true
	}
}

// geo_seam_line puts a right-to-left glyph beside a left-to-right one: the
// boundary between them is a bidi seam carrying two stops at one coordinate.
fn geo_seam_line(para_level u8) Line {
	return Line{
		glyphs:          [geo_rtl_glyph(1, 0, 10), geo_glyph(0, 10, 10)]
		width:           20
		ascent:          8
		descent:         2
		paragraph_level: para_level
	}
}

fn test_caret_stops_edges_and_interior() {
	line := geo_line()
	stops := line.caret_stops()
	assert stops.len == 4
	assert stops[0].pos == 0 && stops[0].at == 0
	assert stops[1].pos == 10 && stops[1].at == 1
	assert stops[2].pos == 20 && stops[2].at == 2
	assert stops[3].pos == 30 && stops[3].at == 3
	// Two glyphs of one cluster meet at an interior boundary: it carries no
	// caret, only the span it touches.
	marked := Line{
		glyphs:  [geo_glyph(0, 0, 10), geo_mark(0, 0)]
		ascent:  8
		descent: 2
	}
	mstops := marked.caret_stops()
	assert mstops.len == 3
	assert mstops[1].at == -1
	assert mstops[1].lo == 0 && mstops[1].hi == 0
}

fn test_hit_test_ltr() {
	line := geo_line()
	before := line.hit_test(-5, 0)
	assert before.index == 0
	assert !before.trailing
	assert before.x == 0 && before.y == 0
	// Left half of glyph 1 is the caret in front of it: slot 1, index 0
	// trailing.
	left := line.hit_test(14, 0)
	assert left.index == 0
	assert left.trailing
	assert left.x == 10
	// Right half is slot 2, index 1 trailing.
	right := line.hit_test(16, 0)
	assert right.index == 1
	assert right.trailing
	assert right.x == 20
	// Exactly the midpoint leans right.
	mid := line.hit_test(15, 0)
	assert mid.index == 1
	assert mid.trailing
	// Past the end clamps to the final caret.
	after := line.hit_test(100, 0)
	assert after.index == 2
	assert after.trailing
	assert after.x == 30
	// The cross axis is ignored.
	assert line.hit_test(14, 999).index == left.index
}

fn test_hit_test_empty_line() {
	empty := Line{}
	h := empty.hit_test(5, 5)
	assert h.index == 0
	assert !h.trailing
	assert h.x == 0
	assert h.y == 0
}

fn test_hit_test_vertical_column() {
	line := geo_vertical_line()
	h := line.hit_test(0, 15)
	assert h.index == 1
	assert h.trailing
	assert h.x == 0
	assert h.y == 20
	top := line.hit_test(0, -5)
	assert top.index == 0
	assert !top.trailing
	assert top.y == 0
}

fn test_hit_test_bidi_seam_side_wins() {
	// Stops at the seam: (10, at 2) then (10, at 0).
	left := geo_seam_line(0).hit_test(9, 0)
	assert left.index == 1
	assert left.trailing
	right := geo_seam_line(0).hit_test(11, 0)
	assert right.index == 0
	assert !right.trailing
	// An exact hit names the same caret in both paragraph directions: the
	// two-stop order flips with the paragraph, so the side picked flips too.
	exact_ltr := geo_seam_line(0).hit_test(10, 0)
	assert exact_ltr.index == 1
	assert exact_ltr.trailing
	exact_rtl := geo_seam_line(1).hit_test(10, 0)
	assert exact_rtl.index == 1
	assert exact_rtl.trailing
}

fn test_hit_at_slot_interior_falls_to_real_stop() {
	// A mark drawn five pixels after its base leaves an interior stop at x=5
	// between the base's edge and the mark's. Naming it must land on a real
	// caret, not on the interior boundary.
	line := Line{
		glyphs:  [geo_glyph(0, 0, 10), geo_mark(0, 5)]
		ascent:  8
		descent: 2
	}
	stops := line.caret_stops()
	assert stops.len == 3
	assert stops[1].at == -1
	h := line.hit_at_slot(stops, 1, 7, true)
	assert h.index == 0
	assert h.trailing
	assert h.x == 5
}

fn test_caret_xy_names_and_snaps() {
	line := geo_line()
	x0, y0 := line.caret_xy(0)
	assert x0 == 0 && y0 == 0
	x3, _ := line.caret_xy(3)
	assert x3 == 30
	// Past the end clamps to the furthest stop.
	xe, _ := line.caret_xy(99)
	assert xe == 30
	xn, _ := line.caret_xy(-1)
	assert xn == 0
	// A position no stop names snaps to the narrowest boundary spanning it:
	// clusters 0 and 2 skip position 1, and the stop at 2 spans 0..2.
	gapped := Line{
		glyphs:  [geo_glyph(0, 0, 10), geo_glyph(2, 10, 10)]
		ascent:  8
		descent: 2
	}
	xs, _ := gapped.caret_xy(1)
	assert xs == 10
	// On the seam line, caret 0 sits at x=10 because the right-to-left run
	// ends there.
	seam_x, _ := geo_seam_line(0).caret_xy(0)
	assert seam_x == 10
	seam_2, _ := geo_seam_line(0).caret_xy(2)
	assert seam_2 == 0
	// Vertical lines answer the caret on y and x stays zero.
	vx, vy := geo_vertical_line().caret_xy(1)
	assert vx == 0
	assert vy == 10
}

fn test_selection_rects_ltr() {
	line := geo_line()
	rects := line.selection_rects(0, 2)
	assert rects.len == 1
	assert rects[0].x == 0
	assert rects[0].w == 20
	assert rects[0].y == -8
	assert rects[0].h == 10
	// Reversed ranges are normalized and empty ones answer nothing.
	assert line.selection_rects(2, 0) == rects
	assert line.selection_rects(1, 1).len == 0
	// A range touching no glyph answers nothing.
	assert line.selection_rects(3, 5).len == 0
}

fn test_selection_rects_split_by_visual_run() {
	// Visual order 0, 2, 1: selecting clusters 0 and 1 is two visual runs.
	line := Line{
		glyphs:  [geo_glyph(0, 0, 10), geo_glyph(2, 10, 10), geo_glyph(1, 20, 10)]
		ascent:  8
		descent: 2
	}
	rects := line.selection_rects(0, 2)
	assert rects.len == 2
	assert rects[0].x == 0 && rects[0].w == 10
	assert rects[1].x == 20 && rects[1].w == 10
	// A contiguous run in visual order is one rect even when its clusters
	// are out of order.
	contiguous := Line{
		glyphs:  [geo_glyph(2, 0, 10), geo_glyph(0, 10, 10), geo_glyph(1, 20, 10)]
		ascent:  8
		descent: 2
	}
	one := contiguous.selection_rects(0, 2)
	assert one.len == 1
	assert one[0].x == 10
	assert one[0].w == 20
}

fn test_selection_rects_vertical() {
	line := geo_vertical_line()
	rects := line.selection_rects(1, 3)
	assert rects.len == 1
	assert rects[0].x == 0
	assert rects[0].w == 5
	assert rects[0].y == 10
	assert rects[0].h == 20
}

fn test_hit_test_last_glyph_and_vertical_snaps() {
	// Right half of the last glyph asks for slot n, which clamps to the end.
	last := geo_line().hit_test(25, 0)
	assert last.index == 2
	assert last.trailing
	assert last.x == 30
	// A gapped vertical line: position 1 is no stop, so it snaps to the
	// boundary spanning it; the ends clamp.
	gapped := Line{
		glyphs:   [geo_vertical_glyph(0, 0, 10), geo_vertical_glyph(2, 20, 10)]
		vertical: true
	}
	gx, gy := gapped.caret_xy(1)
	assert gx == 0
	assert gy == 20
	_, below := gapped.caret_xy(-1)
	assert below == 0
	_, above := gapped.caret_xy(99)
	assert above == 30
}

fn test_selection_rect_extends_to_run_bounds() {
	// A run whose later glyph starts left of its first still boxes the whole
	// run, not just the first glyph's edge.
	odd := Line{
		glyphs:  [geo_glyph(0, 20, 10), geo_glyph(1, 10, 10)]
		ascent:  8
		descent: 2
	}
	rect := odd.selection_rects(0, 2)
	assert rect.len == 1
	assert rect[0].x == 10
	assert rect[0].w == 20
	vertical := Line{
		glyphs:   [geo_vertical_glyph(0, 20, 10), geo_vertical_glyph(1, 10, 10)]
		width:    5
		vertical: true
	}
	vrect := vertical.selection_rects(0, 2)
	assert vrect.len == 1
	assert vrect[0].y == 10
	assert vrect[0].h == 20
}

fn test_glyph_clusters_in_visual_order() {
	line := Line{
		glyphs: [geo_glyph(2, 0, 10), geo_glyph(0, 10, 10), geo_glyph(1, 20, 10)]
	}
	assert line.glyph_clusters() == [2, 0, 1]
	assert Line{}.glyph_clusters() == []
}
