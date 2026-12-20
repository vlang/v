module layout

import math
import os
import text.shape

// Placing pins: pure helpers on hand-built lines first, then the passes that
// need real font metrics through the bundled font.

const place_test_font_path = @VMODROOT + '/examples/assets/fonts/RobotoMono-Regular.ttf'

fn place_test_context() &shape.Context {
	return shape.new_context()
}

fn place_test_font() &shape.Font {
	assert os.is_file(place_test_font_path), 'missing test font ${place_test_font_path}'
	return shape.load_font_file(place_test_font_path) or {
		panic('cannot load test font: ${err}')
	}
}

fn place_near(a f64, b f64) bool {
	return math.abs(a - b) < 1e-6
}

// place_glyph is one glyph with the fields the placing passes read.
fn place_glyph(cluster int, x f64, advance f64, is_mark bool) shape.Glyph {
	return shape.Glyph{
		gid:     u16(cluster + 1)
		cluster: cluster
		x:       x
		advance: advance
		is_mark: is_mark
	}
}

// place_cps builds runes from code points so the source stays ASCII.
fn place_cps(values []int) []rune {
	mut out := []rune{cap: values.len}
	for v in values {
		out << rune(v)
	}
	return out
}

fn test_larger() {
	assert larger(1.0, 2.0) == 2.0
	assert larger(2.0, 1.0) == 2.0
	assert larger(-1.0, 0.0) == 0.0
	assert larger(0.0, 0.0) == 0.0
}

fn test_apply_spacing_letters_words_marks() {
	ctx := place_test_context()
	mut glyphs := [
		place_glyph(0, 0, 10, false),
		place_glyph(1, 0, 5, true),
		place_glyph(2, 0, 10, false),
	]
	cps := place_cps([0x61, 0x62, 0x20]) // a, b, space
	apply_spacing(mut glyphs, ctx.properties, cps, 2.0, 3.0)
	assert glyphs[0].advance == 12.0
	// A mark is not a letter: it gets neither spacing.
	assert glyphs[1].advance == 5.0
	// A space takes letter spacing and word spacing.
	assert glyphs[2].advance == 15.0
	before := glyphs.clone()
	apply_spacing(mut glyphs, ctx.properties, cps, 0.0, 0.0)
	assert glyphs == before
}

fn test_is_space_at() {
	ctx := place_test_context()
	cps := place_cps([0x61, 0x20])
	assert !is_space_at(ctx.properties, cps, 0)
	assert is_space_at(ctx.properties, cps, 1)
	assert !is_space_at(ctx.properties, cps, -1)
	assert !is_space_at(ctx.properties, cps, 2)
}

fn test_expand_tabs_moves_pen_to_stop() {
	mut line := Line{
		glyphs: [
			place_glyph(0, 0, 5, false),
			place_glyph(1, 5, 4, false), // the tab
			place_glyph(2, 9, 5, false),
		]
	}
	expand_tabs(mut line, place_cps([0x61, 0x09, 0x62]), [20.0, 40.0])
	// The tab keeps its left edge and grows to reach the stop; what follows
	// moves with it.
	assert line.glyphs[1].x == 5.0
	assert line.glyphs[1].advance == 15.0
	assert line.glyphs[2].x == 20.0
}

fn test_expand_tabs_mark_rides_base() {
	mut line := Line{
		glyphs: [
			place_glyph(0, 0, 5, false),
			place_glyph(1, 5, 4, false), // the tab
			place_glyph(1, 5, 0, true), // a mark on it
			place_glyph(2, 9, 5, false),
		]
	}
	expand_tabs(mut line, place_cps([0x61, 0x09, 0x62]), [20.0, 40.0])
	// The mark takes the shift and pays nothing for it.
	assert line.glyphs[2].x == 16.0
	assert line.glyphs[2].advance == 0
	assert line.glyphs[3].x == 20.0
}

fn test_expand_tabs_single_stop_past_pen_keeps_advance() {
	mut line := Line{
		glyphs: [
			place_glyph(0, 0, 25, false),
			place_glyph(1, 25, 4, false),
			place_glyph(2, 29, 5, false),
		]
	}
	expand_tabs(mut line, place_cps([0x61, 0x09, 0x62]), [20.0])
	// The one stop is behind the pen and there is no interval to repeat, so
	// nothing moves.
	assert line.glyphs[1].advance == 4.0
	assert line.glyphs[2].x == 29.0
	// A stop ahead of the pen is still a target with only one stop.
	mut ahead := Line{
		glyphs: [
			place_glyph(0, 0, 5, false),
			place_glyph(1, 5, 4, false),
			place_glyph(2, 9, 5, false),
		]
	}
	expand_tabs(mut ahead, place_cps([0x61, 0x09, 0x62]), [20.0])
	assert ahead.glyphs[1].advance == 15.0
	assert ahead.glyphs[2].x == 20.0
}

fn test_expand_tabs_repeats_last_interval() {
	mut line := Line{
		glyphs: [
			place_glyph(0, 0, 5, false),
			place_glyph(1, 5, 4, false),
			place_glyph(2, 9, 5, false),
		]
	}
	expand_tabs(mut line, place_cps([0x61, 0x09, 0x62]), [10.0, 20.0])
	assert line.glyphs[1].advance == 5.0
	assert line.glyphs[2].x == 10.0
	// Past the last stop the last interval repeats: pen 35 with stops 10/20
	// reaches 40.
	mut far := Line{
		glyphs: [
			place_glyph(0, 0, 35, false),
			place_glyph(1, 35, 4, false),
			place_glyph(2, 39, 5, false),
		]
	}
	expand_tabs(mut far, place_cps([0x61, 0x09, 0x62]), [10.0, 20.0])
	assert far.glyphs[1].advance == 5.0
	assert far.glyphs[2].x == 40.0
}

fn test_expand_tabs_skips_unknown_clusters() {
	mut line := Line{
		glyphs: [place_glyph(5, 0, 4, false), place_glyph(-1, 4, 4, false)]
	}
	expand_tabs(mut line, place_cps([0x61, 0x09]), [20.0])
	assert line.glyphs[1].x == 4.0
}

fn test_expand_tabs_empty_inputs() {
	mut line := Line{}
	expand_tabs(mut line, place_cps([0x09]), [10.0])
	assert line.glyphs.len == 0
	mut other := Line{
		glyphs: [place_glyph(0, 0, 4, false)]
	}
	expand_tabs(mut other, place_cps([0x09]), [])
	assert other.glyphs[0].advance == 4.0
}

fn test_expand_tabs_equal_stops_have_no_interval() {
	mut line := Line{
		glyphs: [place_glyph(0, 0, 35, false), place_glyph(1, 35, 4, false)]
	}
	expand_tabs(mut line, place_cps([0x61, 0x09]), [20.0, 20.0])
	// Past the last stop with a zero interval: nothing to repeat.
	assert line.glyphs[1].advance == 4.0
}

fn test_word_kashida_points() {
	ctx := place_test_context()
	beh := [rune(0x0628), rune(0x0628), rune(0x0628)]
	// Every gap between two dual-joining letters is a point, listed from the
	// word end toward its start.
	assert word_kashida_points(ctx.properties, beh, 0) == [2, 1]
	// The base offset is added to every point.
	assert word_kashida_points(ctx.properties, beh, 10) == [12, 11]
	// A mark is skipped when finding letters.
	marked := [rune(0x0628), rune(0x064E), rune(0x0628)]
	assert word_kashida_points(ctx.properties, marked, 0) == [2]
	// A lam-alef pair is skipped: a tatweel there would break the ligature.
	lam_alef := [rune(0x0644), rune(0x0627)]
	assert word_kashida_points(ctx.properties, lam_alef, 0) == []
	// A right-joining letter has no gap after it.
	assert word_kashida_points(ctx.properties, [rune(0x0627), rune(0x0627)], 0) == []
}

fn test_kashida_points_per_word() {
	ctx := place_test_context()
	// Two words: each word's points come before the next word's.
	cps := [rune(0x0628), rune(0x0628), rune(0x20), rune(0x0628), rune(0x0628)]
	assert kashida_points(ctx.properties, cps) == [1, 4]
}

fn test_kashida_relayout_rebases_clusters() {
	ctx := place_test_context()
	fs := shape.new_font_set_of(place_test_font())
	cps := [rune(0x0628), rune(0x0628), rune(0x0628)]
	line := kashida_relayout(ctx, cps, .auto, fs, 16.0, &LayoutOptions{}, 2) or {
		panic('expected a kashida line')
	}
	assert line.glyphs.len > 0
	for g in line.glyphs {
		// Every cluster names a character of the caller's text, not of the
		// grown text the tatweels made.
		assert g.cluster >= 0
		assert g.cluster < cps.len
	}
}

fn test_shift_line_moves_marks_too() {
	mut line := Line{
		glyphs: [place_glyph(0, 0, 10, false), place_glyph(0, 0, 0, true)]
	}
	shift_line(mut line, 5.0)
	assert line.glyphs[0].x == 5.0
	assert line.glyphs[1].x == 5.0
	// A zero shift is a no-op.
	shift_line(mut line, 0.0)
	assert line.glyphs[0].x == 5.0
}

fn test_stretch_spaces() {
	ctx := place_test_context()
	mut line := Line{
		glyphs: [
			place_glyph(0, 0, 10, false),
			place_glyph(1, 10, 5, false),
			place_glyph(2, 15, 10, false),
		]
	}
	cps := place_cps([0x61, 0x20, 0x62])
	assert stretch_spaces(mut line, ctx.properties, cps, 4.0)
	assert place_near(line.glyphs[1].advance, 9.0)
	// Everything after the widened space moves by the same share.
	assert place_near(line.glyphs[2].x, 19.0)
	// No space, no stretch.
	mut word := Line{
		glyphs: [place_glyph(0, 0, 10, false)]
	}
	assert !stretch_spaces(mut word, ctx.properties, place_cps([0x61]), 4.0)
	// No slack, no stretch.
	mut no_slack := Line{
		glyphs: [place_glyph(0, 0, 10, false), place_glyph(1, 10, 5, false)]
	}
	assert !stretch_spaces(mut no_slack, ctx.properties, place_cps([0x61, 0x20]), 0.0)
}

fn test_apply_align_noops() {
	ctx := place_test_context()
	fs := shape.new_font_set_of(place_test_font())
	line := layout_paragraph(ctx, 'abc'.runes(), .auto, fs, 16.0)
	// Left mode does nothing even with a width.
	mut left := line
	apply_align(ctx, mut left, 'abc'.runes(), 0, 3, .auto, fs, 16.0, &LayoutOptions{}, line.width * 2,
		false)
	assert place_near(left.width, line.width)
	assert place_near(left.glyphs[0].x, line.glyphs[0].x)
	// Justify leaves the paragraph's last line flush.
	mut last := line
	apply_align(ctx, mut last, 'abc'.runes(), 0, 3, .auto, fs, 16.0, &LayoutOptions{
		align: .justify
	}, line.width * 2, true)
	assert place_near(last.width, line.width)
	// A target the line already fills changes nothing.
	mut filled := line
	apply_align(ctx, mut filled, 'abc'.runes(), 0, 3, .auto, fs, 16.0, &LayoutOptions{
		align: .center
	}, line.width / 2, false)
	assert place_near(filled.glyphs[0].x, line.glyphs[0].x)
}

fn test_apply_align_justify_stretches_spaces() {
	ctx := place_test_context()
	fs := shape.new_font_set_of(place_test_font())
	cps := 'a b'.runes()
	line := layout_paragraph(ctx, cps, .auto, fs, 16.0)
	target := line.width * 2
	mut stretched := line
	apply_align(ctx, mut stretched, cps, 0, cps.len, .auto, fs, 16.0, &LayoutOptions{
		align: .justify
	}, target, false)
	assert place_near(stretched.width, target)
}

fn test_apply_align_arabic_without_kashida_font_stretches_spaces() {
	ctx := place_test_context()
	fs := shape.new_font_set_of(place_test_font())
	cps := [rune(0x0628), rune(0x0628), rune(0x20), rune(0x0628)]
	line := layout_paragraph(ctx, cps, .auto, fs, 16.0)
	target := line.width * 2
	mut stretched := line
	apply_align(ctx, mut stretched, cps, 0, cps.len, .auto, fs, 16.0, &LayoutOptions{
		align: .justify
	}, target, false)
	// Whether kashida buys part of the slack or all of it goes to spaces,
	// the line ends at the target.
	assert place_near(stretched.width, target)
}

// place_bidi is a minimal resolved paragraph: visual order, visibility and
// levels are all the placing walk reads.
fn place_bidi(order []int, visible []bool) shape.BidiResult {
	return shape.BidiResult{
		visual_order:    order
		visible:         visible
		levels:          []u8{len: order.len}
		paragraph_level: 0
	}
}

fn test_place_glyphs_dense_accumulates() {
	placed := [place_glyph(0, 0, 5, false), place_glyph(1, 0, 7, false), place_glyph(2, 0, 3, false)]
	out := place_glyphs(placed, place_bidi([0, 1, 2], [true, true, true]), [0, 1, 2])
	assert out.len == 3
	assert out[0].x == 0
	assert out[1].x == 5
	assert out[2].x == 12
}

fn test_place_glyphs_honours_visual_order_and_origin() {
	placed := [place_glyph(0, 0, 5, false), place_glyph(1, 0, 7, false), place_glyph(2, 0, 3, false)]
	out := place_glyphs(placed, place_bidi([0, 1, 2], [true, true, true]), [2, 1, 0])
	assert out.len == 3
	assert out[0].cluster == 2
	assert out[0].x == 0
	assert out[1].cluster == 1
	assert out[1].x == 3
	assert out[2].cluster == 0
	assert out[2].x == 10
}

fn test_place_glyphs_skips_invisible() {
	placed := [place_glyph(0, 0, 5, false), place_glyph(1, 0, 7, false), place_glyph(2, 0, 3, false)]
	out := place_glyphs(placed, place_bidi([0, 1, 2], [true, false, true]), [0, 1, 2])
	assert out.len == 2
	assert out[0].cluster == 0
	assert out[1].cluster == 2
	assert out[1].x == 5
}

fn test_place_glyphs_repeated_origin_draws_once() {
	placed := [place_glyph(0, 0, 5, false), place_glyph(1, 0, 7, false), place_glyph(2, 0, 3, false)]
	out := place_glyphs(placed, place_bidi([0, 1, 2], [true, true, true]), [0, 0, 1])
	assert out.len == 2
	assert out[0].cluster == 0
	assert out[1].cluster == 1
	assert out[1].x == 5
}

fn test_place_glyphs_multiple_glyphs_one_cluster() {
	// A split character owns several glyphs: all are drawn, in placement
	// order, and the pen moves past each.
	placed := [place_glyph(0, 0, 5, false), place_glyph(0, 0, 4, false), place_glyph(1, 0, 6, false)]
	out := place_glyphs(placed, place_bidi([0, 1], [true, true]), [0, 1])
	assert out.len == 3
	assert out[0].cluster == 0
	assert out[0].x == 0
	assert out[1].cluster == 0
	assert out[1].x == 5
	assert out[2].cluster == 1
	assert out[2].x == 9
}

fn test_place_glyphs_maps_fallback_negative_cluster() {
	placed := [place_glyph(-1, 0, 5, false), place_glyph(0, 0, 7, false)]
	out := place_glyphs(placed, place_bidi([0, 1], [true, true]), [0, 1])
	assert out.len == 1
	assert out[0].cluster == 0
	assert out[0].x == 0
}

fn test_place_glyphs_maps_fallback_huge_cluster() {
	placed := [place_glyph(0, 0, 5, false), place_glyph(10000, 0, 7, false)]
	out := place_glyphs(placed, place_bidi([0, 1], [true, true]), [0, 10000])
	assert out.len == 2
	assert out[1].cluster == 10000
	assert out[1].x == 5
}

fn test_place_glyphs_vertical_dense() {
	f := place_test_font()
	mut g0 := f.glyph_for(`a`, 16.0)
	mut g1 := f.glyph_for(`b`, 16.0)
	g0.cluster = 0
	g1.cluster = 1
	placed := [g0, g1]
	out := place_glyphs_vertical(placed, place_bidi([0, 1], [true, true]), [0, 1], 16.0)
	assert out.len == 2
	// The pen runs down by each advance; the column centers the glyphs.
	assert out[1].y > out[0].y
	assert out[0].x == out[1].x
	assert out[0].advance == g0.advance
}

fn test_place_glyphs_vertical_maps_negative_cluster() {
	f := place_test_font()
	mut g0 := f.glyph_for(`a`, 16.0)
	mut g1 := f.glyph_for(`b`, 16.0)
	g0.cluster = -1
	g1.cluster = 0
	out := place_glyphs_vertical([g0, g1], place_bidi([0, 1], [true, true]), [0, 1], 16.0)
	assert out.len == 1
	assert out[0].cluster == 0
	assert out[0].y == 0
}

fn test_measure_line_box_and_height() {
	f := place_test_font()
	mut g0 := f.glyph_for(`H`, 16.0)
	mut g1 := f.glyph_for(`x`, 16.0)
	g1.x = 10.0
	mut line := Line{
		glyphs: [g0, g1]
	}
	measure_line(mut line, 16.0, &LayoutOptions{})
	assert line.width > 10.0
	assert line.ascent >= f.ascent(16.0) - 1e-9
	assert line.descent >= f.descent(16.0) - 1e-9
	assert line.line_height > 0
	mut tall := Line{
		glyphs: [f.glyph_for(`H`, 16.0)]
	}
	measure_line(mut tall, 16.0, &LayoutOptions{
		line_height: 100.0
	})
	assert tall.line_height == 100.0
}

fn test_measure_line_takes_tallest_font() {
	mono := place_test_font()
	other := shape.load_font_file(@VMODROOT + '/examples/assets/fonts/Imprima-Regular.ttf') or {
		panic('cannot load second test font: ${err}')
	}
	mut g0 := mono.glyph_for(`H`, 16.0)
	mut g1 := other.glyph_for(`H`, 16.0)
	g1.x = 20.0
	mut line := Line{
		glyphs: [g0, g1]
	}
	measure_line(mut line, 16.0, &LayoutOptions{})
	// The extent is the largest contributor, not the first font's.
	assert line.ascent >= mono.ascent(16.0) - 1e-9
	assert line.ascent >= other.ascent(16.0) - 1e-9
	assert line.descent >= mono.descent(16.0) - 1e-9
	assert line.descent >= other.descent(16.0) - 1e-9
}

fn test_measure_vertical_line() {
	f := place_test_font()
	mut g0 := f.glyph_for(`a`, 16.0)
	mut g1 := f.glyph_for(`b`, 16.0)
	g1.y = 20.0
	// A mark deep down the column is skipped by the measurement.
	mut mark := f.mark_glyph(rune(0x301), 16.0)
	mark.y = 100.0
	mut line := Line{
		glyphs:   [g0, g1, mark]
		vertical: true
	}
	measure_vertical_line(mut line, 16.0, &LayoutOptions{})
	assert place_near(line.width, larger(g0.advance, g1.advance))
	assert place_near(line.height, 20.0 + g1.advance)
	assert place_near(line.line_height, line.width)
	mut second := Line{
		glyphs:   [f.glyph_for(`a`, 16.0)]
		vertical: true
	}
	measure_vertical_line(mut second, 16.0, &LayoutOptions{
		line_height: 77.0
	})
	assert second.line_height == 77.0
}

fn test_draw_order_letters_before_marks() {
	line := Line{
		glyphs: [place_glyph(0, 0, 10, false), place_glyph(0, 0, 0, true),
			place_glyph(1, 10, 10, false), place_glyph(1, 10, 0, true)]
	}
	order := line.draw_order()
	assert order.len == 4
	assert !order[0].is_mark
	assert !order[1].is_mark
	assert order[2].is_mark
	assert order[3].is_mark
	// Relative order inside each group is kept.
	assert order[0].cluster == 0
	assert order[1].cluster == 1
	assert Line{}.draw_order().len == 0
}
