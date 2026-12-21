module layout

import math
import os
import text.shape

// layout_test_font_path is the repository's bundled monospaced font, the same
// file text's smoke test uses: one real font rather than a fixture invented
// for these tests.
const layout_test_font_path = @VMODROOT + '/examples/assets/fonts/RobotoMono-Regular.ttf'

// new_test_context decodes the Unicode tables the pipeline reads. Each test
// builds its own so nothing depends on another test's state.
fn new_test_context() &shape.Context {
	return shape.new_context()
}

// load_test_font parses the bundled font. The path is asserted first so a
// missing asset reports the file rather than a parse error.
fn load_test_font() &shape.Font {
	assert os.is_file(layout_test_font_path), 'missing test font ${layout_test_font_path}'
	return shape.load_font_file(layout_test_font_path) or {
		panic('cannot load test font: ${err}')
	}
}

// new_test_font_set wraps the bundled font in the one-font chain the
// pipeline takes.
fn new_test_font_set() &shape.FontSet {
	return shape.new_font_set_of(load_test_font())
}

// near reports whether two pixel measurements agree to float rounding.
fn near(a f64, b f64) bool {
	return math.abs(a - b) < 1e-6
}

// single_advance is the advance of one ASCII letter at 16 pixels. The
// wrapping tests derive their widths from it rather than hard-coding a
// font's metrics.
fn single_advance(f &shape.Font) f64 {
	return f.glyph_advance(f.glyph_index(`a`), 16.0)
}

fn test_layout_hello_positions() {
	ctx := new_test_context()
	fs := new_test_font_set()
	line := layout_paragraph(ctx, 'hello'.runes(), .auto, fs, 16.0)
	assert line.glyphs.len == 5
	assert !line.vertical
	assert line.paragraph_level == 0
	assert line.width > 0
	assert line.ascent > 0
	assert line.descent > 0
	assert line.line_height > 0
	mut prev_x := -1.0
	for i, g in line.glyphs {
		assert g.cluster == i
		assert g.advance > 0
		assert g.x >= prev_x
		prev_x = g.x
	}
	assert near(line.glyphs[0].x, 0)
	last := line.glyphs[line.glyphs.len - 1]
	assert near(line.width, last.x + last.advance)
}

fn test_layout_empty_text() {
	ctx := new_test_context()
	fs := new_test_font_set()
	line := layout_paragraph(ctx, []rune{}, .auto, fs, 16.0)
	assert line.glyphs.len == 0
	assert line.width == 0
	assert line.ascent == 0
	assert line.descent == 0
	assert line.line_height == 0
	assert line.paragraph_level == 0
}

fn test_layout_line_height_option() {
	ctx := new_test_context()
	fs := new_test_font_set()
	line := layout_paragraph_with(ctx, 'hello'.runes(), .auto, fs, 16.0, &LayoutOptions{
		line_height: 42.0
	})
	assert near(line.line_height, 42.0)
}

fn test_layout_letter_and_word_spacing() {
	ctx := new_test_context()
	fs := new_test_font_set()
	plain := layout_paragraph(ctx, 'a b'.runes(), .auto, fs, 16.0)
	mut letters := 0
	for g in plain.glyphs {
		if !g.is_mark {
			letters++
		}
	}
	spaced := layout_paragraph_with(ctx, 'a b'.runes(), .auto, fs, 16.0, &LayoutOptions{
		letter_spacing: 2.0
	})
	assert near(spaced.width - plain.width, f64(letters) * 2.0)
	worded := layout_paragraph_with(ctx, 'a b'.runes(), .auto, fs, 16.0, &LayoutOptions{
		word_spacing: 5.0
	})
	assert near(worded.width - plain.width, 5.0)
	// Zero spacing is the plain answer, field for field.
	zeroed := layout_paragraph_with(ctx, 'a b'.runes(), .auto, fs, 16.0, &LayoutOptions{
		letter_spacing: 0.0
		word_spacing:   0.0
	})
	assert near(zeroed.width, plain.width)
}

fn test_layout_vertical_column() {
	ctx := new_test_context()
	fs := new_test_font_set()
	line := layout_paragraph_with(ctx, 'abc'.runes(), .auto, fs, 16.0, &LayoutOptions{
		vertical: true
	})
	assert line.vertical
	assert line.glyphs.len == 3
	assert line.height > 0
	assert line.width > 0
	assert line.ascent == 0
	assert line.descent == 0
	assert near(line.line_height, line.width)
	mut prev_y := -1e18
	for g in line.glyphs {
		assert g.y >= prev_y
		prev_y = g.y
	}
	// A caller's line height wins over the column width.
	tall := layout_paragraph_with(ctx, 'abc'.runes(), .auto, fs, 16.0, &LayoutOptions{
		vertical:    true
		line_height: 30.0
	})
	assert near(tall.line_height, 30.0)
}

fn test_layout_rtl_reverses_glyphs() {
	ctx := new_test_context()
	fs := new_test_font_set()
	// Four Hebrew letters, written with rune() so the source stays plain
	// ASCII. The paragraph direction is right to left, so visual order is
	// the reverse of input order.
	cps := [rune(0x05E9), rune(0x05DC), rune(0x05D5), rune(0x05DD)]
	line := layout_paragraph(ctx, cps, .auto, fs, 16.0)
	assert line.paragraph_level == 1
	assert line.glyphs.len == 4
	assert line.glyphs[0].cluster == 3
	assert line.glyphs[3].cluster == 0
	for g in line.glyphs {
		assert g.rtl
	}
}

fn test_layout_mixed_direction_flags() {
	ctx := new_test_context()
	fs := new_test_font_set()
	// "ab" then a space then two Hebrew letters: the paragraph is left to
	// right, and the per-glyph flag is what tells the two runs apart.
	cps := [rune(0x61), rune(0x62), rune(0x20), rune(0x05E9), rune(0x05DC)]
	line := layout_paragraph(ctx, cps, .auto, fs, 16.0)
	assert line.paragraph_level == 0
	mut saw_rtl := false
	mut saw_ltr := false
	for g in line.glyphs {
		if g.rtl {
			saw_rtl = true
		} else {
			saw_ltr = true
		}
	}
	assert saw_rtl
	assert saw_ltr
	// A forced right-to-left direction on Latin text reports level one; the
	// letters themselves resolve to level two, so their run still draws left
	// to right and no glyph is flagged rtl.
	forced := layout_paragraph(ctx, 'abc'.runes(), .rtl, fs, 16.0)
	assert forced.paragraph_level == 1
	assert forced.glyphs[0].cluster == 0
	assert !forced.glyphs[0].rtl
}

fn test_layout_tab_stops() {
	ctx := new_test_context()
	fs := new_test_font_set()
	f := fs.fonts[0]
	adv := single_advance(f)
	line := layout_paragraph_with(ctx, 'a\tb'.runes(), .auto, fs, 16.0, &LayoutOptions{
		tab_stops: [adv * 2.0, adv * 4.0]
	})
	assert line.glyphs.len == 3
	tab := line.glyphs[1]
	assert tab.cluster == 1
	// The tab starts where the letter left the pen and its advance reaches
	// the first stop past it.
	assert near(tab.x, adv)
	assert near(tab.advance, adv)
	assert near(line.glyphs[2].x, adv * 2.0)
	// One stop has no interval to repeat, so the tab keeps its font advance.
	plain := layout_paragraph(ctx, 'a\tb'.runes(), .auto, fs, 16.0)
	one := layout_paragraph_with(ctx, 'a\tb'.runes(), .auto, fs, 16.0, &LayoutOptions{
		tab_stops: [adv * 2.0]
	})
	assert near(one.glyphs[1].advance, plain.glyphs[1].advance)
	assert near(one.glyphs[2].x, plain.glyphs[2].x)
	// The stops are a set, not a sorted list: the least stop past the pen
	// wins whatever the caller's order.
	unsorted := layout_paragraph_with(ctx, 'a\tb'.runes(), .auto, fs, 16.0, &LayoutOptions{
		tab_stops: [adv * 4.0, adv * 2.0]
	})
	assert near(unsorted.glyphs[2].x, adv * 2.0)
}

fn test_layout_variation_selector() {
	ctx := new_test_context()
	fs := new_test_font_set()
	// A variation selector takes the glyph memo's uncached path; the line
	// still lays out and the selector draws nothing of its own.
	line := layout_paragraph(ctx, [rune(0x2764), rune(0xFE0F)], .auto, fs, 16.0)
	assert line.glyphs.len > 0
	assert line.glyphs.len <= 2
}

fn test_layout_align_modes() {
	ctx := new_test_context()
	fs := new_test_font_set()
	plain := layout_paragraph(ctx, 'abc'.runes(), .auto, fs, 16.0)
	target := plain.width * 2.0
	center := layout_paragraph_with(ctx, 'abc'.runes(), .auto, fs, 16.0, &LayoutOptions{
		align:       .center
		align_width: target
	})
	assert near(center.width, plain.width)
	assert near(center.glyphs[0].x, (target - plain.width) / 2.0)
	right := layout_paragraph_with(ctx, 'abc'.runes(), .auto, fs, 16.0, &LayoutOptions{
		align:       .right
		align_width: target
	})
	assert near(right.glyphs[0].x, target - plain.width)
	// Justify stretches the spaces to fill the target.
	justified := layout_paragraph_with(ctx, 'a b c'.runes(), .auto, fs, 16.0, &LayoutOptions{
		align:       .justify
		align_width: target
	})
	assert near(justified.width, target)
	// left is the default and a no-op even with a width.
	left := layout_paragraph_with(ctx, 'abc'.runes(), .auto, fs, 16.0, &LayoutOptions{
		align:       .left
		align_width: target
	})
	assert near(left.glyphs[0].x, 0)
}

fn test_profiler_records_stages() {
	ctx := new_test_context()
	fs := new_test_font_set()
	mut prof := Profiler{}
	line := layout_paragraph_profiled(ctx, 'hello'.runes(), .auto, fs, 16.0, &LayoutOptions{}, mut
		prof)
	assert line.glyphs.len == 5
	assert prof.enabled
	for s in [Stage.segment, Stage.reorder, Stage.gsub, Stage.gpos, Stage.place] {
		assert prof.stage_calls(s) > 0
		assert prof.stage_units(s) > 0
	}
	assert prof.total_ticks() >= prof.stage_ticks(.segment)
	// The zero profiler is silent and spends no clock.
	silent := Profiler{}
	assert silent.total_ticks() == 0
	assert silent.stage_calls(.segment) == 0
	// The stage ordinals are the array slots, in pipeline order.
	assert int(Stage.segment) == 0
	assert int(Stage.reorder) == 1
	assert int(Stage.gsub) == 2
	assert int(Stage.gpos) == 3
	assert int(Stage.place) == 4
}

fn test_wrap_paragraph_wide_is_one_line() {
	ctx := new_test_context()
	fs := new_test_font_set()
	lines := wrap_paragraph(ctx, 'hello world'.runes(), .auto, fs, 16.0, 10000.0)
	assert lines.len == 1
	assert lines[0].from == 0
	assert lines[0].to == 11
	assert lines[0].line.glyphs.len == 11
}

fn test_wrap_paragraph_narrow_covers_text() {
	ctx := new_test_context()
	fs := new_test_font_set()
	full := layout_paragraph(ctx, 'hello world'.runes(), .auto, fs, 16.0)
	lines := wrap_paragraph(ctx, 'hello world'.runes(), .auto, fs, 16.0, full.width / 2.0)
	assert lines.len >= 2
	mut covered := 0
	for l in lines {
		assert l.from == covered
		assert l.to > l.from
		covered = l.to
	}
	assert covered == 11
}

fn test_wrap_word_mode_overflows_one_word() {
	ctx := new_test_context()
	fs := new_test_font_set()
	f := fs.fonts[0]
	adv := single_advance(f)
	lines := wrap_paragraph(ctx, 'abcdef'.runes(), .auto, fs, 16.0, adv * 2.5)
	assert lines.len == 1
	assert lines[0].line.width > adv * 2.5
}

fn test_wrap_char_mode_splits_every_fitting_pair() {
	ctx := new_test_context()
	fs := new_test_font_set()
	f := fs.fonts[0]
	adv := single_advance(f)
	lines := wrap_paragraph_with(ctx, 'abcdef'.runes(), .auto, fs, 16.0, adv * 2.5, &LayoutOptions{
		wrap_mode: .char
	})
	assert lines.len == 3
	mut covered := 0
	for l in lines {
		assert l.from == covered
		assert l.to - l.from == 2
		assert l.line.width <= adv * 2.5 + 1e-6
		covered = l.to
	}
	assert covered == 6
}

fn test_wrap_word_char_mode_splits_overlong_word() {
	ctx := new_test_context()
	fs := new_test_font_set()
	f := fs.fonts[0]
	adv := single_advance(f)
	lines := wrap_paragraph_with(ctx, 'abcdef'.runes(), .auto, fs, 16.0, adv * 2.5, &LayoutOptions{
		wrap_mode: .word_char
	})
	assert lines.len == 3
	mut covered := 0
	for l in lines {
		assert l.from == covered
		covered = l.to
	}
	assert covered == 6
}

fn test_wrap_char_mode_keeps_mark_with_base() {
	ctx := new_test_context()
	fs := new_test_font_set()
	// A combining mark may not start a line, so even at an impossible width
	// the first split comes after the mark, not between it and its base.
	cps := [rune(0x61), rune(0x301), rune(0x62)]
	lines := wrap_paragraph_with(ctx, cps, .auto, fs, 16.0, 0.1, &LayoutOptions{
		wrap_mode: .word_char
	})
	assert lines.len > 0
	assert lines[0].to == 2
}

fn test_wrap_mandatory_newline() {
	ctx := new_test_context()
	fs := new_test_font_set()
	lines := wrap_paragraph(ctx, 'ab\ncd'.runes(), .auto, fs, 16.0, 10000.0)
	assert lines.len == 2
	assert lines[0].from == 0
	assert lines[0].to == 2
	assert lines[1].from == 3
	assert lines[1].to == 5
}

fn test_wrap_vertical_columns() {
	ctx := new_test_context()
	fs := new_test_font_set()
	full := layout_paragraph_with(ctx, 'ab cd ef'.runes(), .auto, fs, 16.0, &LayoutOptions{
		vertical: true
	})
	lines := wrap_paragraph_with(ctx, 'ab cd ef'.runes(), .auto, fs, 16.0, full.height / 2.0, &LayoutOptions{
		vertical: true
	})
	assert lines.len >= 2
	mut covered := 0
	for l in lines {
		assert l.line.vertical
		assert l.from == covered
		assert l.to > l.from
		covered = l.to
	}
	assert covered == 8
}

fn test_wrap_policy_uax14_matches_default() {
	ctx := new_test_context()
	fs := new_test_font_set()
	full := layout_paragraph(ctx, 'hello world again'.runes(), .auto, fs, 16.0)
	width := full.width / 3.0
	plain := wrap_paragraph_with(ctx, 'hello world again'.runes(), .auto, fs, 16.0, width, &LayoutOptions{})
	policy := wrap_paragraph_with_policy(ctx, 'hello world again'.runes(), .auto, fs, 16.0, width, &LayoutOptions{},
		Uax14Breaks{})
	assert policy.len == plain.len
	for i in 0 .. plain.len {
		assert policy[i].from == plain[i].from
		assert policy[i].to == plain[i].to
	}
	// The policy entry point answers the same positions as the free function.
	ops := Uax14Breaks{}.opportunities(ctx, 'hello world'.runes(), true)
	assert ops == break_opportunities(ctx, 'hello world'.runes(), true)
}

fn test_wrap_hyphenated_at_pattern_point() {
	ctx := new_test_context()
	fs := new_test_font_set()
	f := fs.fonts[0]
	adv := single_advance(f)
	hy_gid := f.glyph_index(`-`)
	assert hy_gid != 0
	hy_adv := f.glyph_advance(hy_gid, 16.0)
	max_width := 3.0 * adv + hy_adv + 0.5
	lines := wrap_paragraph_with_policy(ctx, 'abcdef'.runes(), .auto, fs, 16.0, max_width, &LayoutOptions{},
		HyphenBreaks{
			patterns: ['c1d']
		})
	assert lines.len == 2
	assert lines[0].to == 3
	assert lines[1].from == 3
	assert lines[1].to == 6
	hy := lines[0].line.glyphs[lines[0].line.glyphs.len - 1]
	assert hy.gid == hy_gid
	assert hy.cluster == 3
	assert near(hy.x, 3.0 * adv)
	assert near(lines[0].line.width, 3.0 * adv + hy_adv)
}

fn test_hyphen_breaks_uses_generated_table() {
	ctx := new_test_context()
	ops := HyphenBreaks{}.opportunities(ctx, 'hyphenation'.runes(), true)
	mut starts := []int{}
	for o in ops {
		if o.hyphen {
			starts << o.start
		}
	}
	// The documented US-English example: hy-phen-ation.
	assert starts == [2, 6]
}

fn test_wrap_aligns_lines() {
	ctx := new_test_context()
	fs := new_test_font_set()
	cps := 'hello world again'.runes()
	full := layout_paragraph(ctx, cps, .auto, fs, 16.0)
	width := full.width / 2.0
	// Center shifts each line by half its slack inside the wrap width.
	centered := wrap_paragraph_with(ctx, cps, .auto, fs, 16.0, width, &LayoutOptions{
		align: .center
	})
	assert centered.len >= 2
	for l in centered {
		// A line at or past the target has no slack and is left alone.
		if l.line.glyphs.len > 0 && l.line.width < width {
			assert near(l.line.glyphs[0].x, (width - l.line.width) / 2.0)
		}
	}
	// Justify stretches every line but the last to the wrap width.
	justified := wrap_paragraph_with(ctx, cps, .auto, fs, 16.0, width, &LayoutOptions{
		align: .justify
	})
	assert justified.len >= 2
	for i, l in justified {
		if i < justified.len - 1 && l.line.glyphs.len > 0 && l.line.width < width {
			assert near(l.line.width, width)
		}
	}
}

fn test_measure_paragraph_agrees_with_line() {
	ctx := new_test_context()
	fs := new_test_font_set()
	full := layout_paragraph(ctx, 'hello world'.runes(), .auto, fs, 16.0)
	m := measure_paragraph(ctx, 'hello world'.runes(), .auto, fs, 16.0)
	assert near(m.max_content_width, full.width)
	assert m.min_content_width > 0
	assert m.min_content_width < m.max_content_width
	assert near(m.ascent, full.ascent)
	assert near(m.descent, full.descent)
	assert near(m.line_height, full.line_height)
	taller := measure_paragraph_with(ctx, 'hello world'.runes(), .auto, fs, 16.0, &LayoutOptions{
		line_height: 50.0
	})
	assert near(taller.line_height, 50.0)
	// One word has no break inside it, so its narrowest is its widest.
	one := measure_paragraph(ctx, 'hello'.runes(), .auto, fs, 16.0)
	assert near(one.min_content_width, one.max_content_width)
	// Nothing measured is the zero value.
	assert measure_paragraph(ctx, []rune{}, .auto, fs, 16.0) == TextMetrics{}
}

fn test_string_wrappers_match_rune_entries() {
	ctx := new_test_context()
	fs := new_test_font_set()
	text := 'hello world'
	cps := text.runes()
	opts := LayoutOptions{
		letter_spacing: 1.0
	}
	a := layout_paragraph_str(ctx, text, .auto, fs, 16.0)
	b := layout_paragraph(ctx, cps, .auto, fs, 16.0)
	assert a.glyphs.len == b.glyphs.len
	assert near(a.width, b.width)
	c := layout_paragraph_str_with(ctx, text, .auto, fs, 16.0, &opts)
	d := layout_paragraph_with(ctx, cps, .auto, fs, 16.0, &opts)
	assert near(c.width, d.width)
	mut prof := Profiler{}
	e := layout_paragraph_profiled_str(ctx, text, .auto, fs, 16.0, &opts, mut prof)
	assert near(e.width, d.width)
	assert prof.enabled
	width := d.width / 2.0
	w1 := wrap_paragraph_str(ctx, text, .auto, fs, 16.0, width)
	w2 := wrap_paragraph(ctx, cps, .auto, fs, 16.0, width)
	assert w1.len == w2.len
	w3 := wrap_paragraph_str_with(ctx, text, .auto, fs, 16.0, width, &opts)
	w4 := wrap_paragraph_with(ctx, cps, .auto, fs, 16.0, width, &opts)
	assert w3.len == w4.len
	w5 := wrap_paragraph_str_with_policy(ctx, text, .auto, fs, 16.0, width, &opts, Uax14Breaks{})
	w6 := wrap_paragraph_with_policy(ctx, cps, .auto, fs, 16.0, width, &opts, Uax14Breaks{})
	assert w5.len == w6.len
	ops1 := break_opportunities_str(ctx, text, true)
	ops2 := break_opportunities(ctx, cps, true)
	assert ops1 == ops2
	m1 := measure_paragraph_str(ctx, text, .auto, fs, 16.0)
	m2 := measure_paragraph(ctx, cps, .auto, fs, 16.0)
	assert near(m1.max_content_width, m2.max_content_width)
	m3 := measure_paragraph_str_with(ctx, text, .auto, fs, 16.0, &opts)
	m4 := measure_paragraph_with(ctx, cps, .auto, fs, 16.0, &opts)
	assert near(m3.min_content_width, m4.min_content_width)
	cut := d.width / 2.0
	el1 := ellipsize_line_str(ctx, text, .auto, fs, 16.0, cut, &opts, .end)
	el2 := ellipsize_line(ctx, cps, .auto, fs, 16.0, cut, &opts, .end)
	assert el1.glyphs.len == el2.glyphs.len
	assert near(el1.width, el2.width)
}

fn test_ellipsize_line_modes() {
	ctx := new_test_context()
	fs := new_test_font_set()
	f := fs.fonts[0]
	assert f.has_glyph(rune(0x2026))
	el_gid := f.glyph_index(rune(0x2026))
	el_adv := f.glyph_advance(el_gid, 16.0)
	cps := 'hello world hello'.runes()
	full := layout_paragraph(ctx, cps, .auto, fs, 16.0)
	max_width := full.width * 0.6
	opts := LayoutOptions{}
	none_mode := ellipsize_line(ctx, cps, .auto, fs, 16.0, max_width, &opts, .none)
	assert near(none_mode.width, full.width)
	end := ellipsize_line(ctx, cps, .auto, fs, 16.0, max_width, &opts, .end)
	assert end.width <= max_width + 1e-6
	assert end.glyphs.len < full.glyphs.len
	assert end.glyphs[end.glyphs.len - 1].gid == el_gid
	start := ellipsize_line(ctx, cps, .auto, fs, 16.0, max_width, &opts, .start)
	assert start.width <= max_width + 1e-6
	assert start.glyphs[0].gid == el_gid
	middle := ellipsize_line(ctx, cps, .auto, fs, 16.0, max_width, &opts, .middle)
	assert middle.width <= max_width + 1e-6
	mut el_at := -1
	for i, g in middle.glyphs {
		if g.gid == el_gid {
			el_at = i
		}
	}
	assert el_at > 0
	assert el_at < middle.glyphs.len - 1
	// A width narrower than the ellipsis itself leaves the ellipsis alone.
	lone := ellipsize_line(ctx, cps, .auto, fs, 16.0, el_adv * 0.5, &opts, .end)
	assert lone.glyphs.len == 1
	assert lone.glyphs[0].gid == el_gid
	assert near(lone.width, el_adv)
	// An empty paragraph is returned as laid out.
	empty := ellipsize_line(ctx, []rune{}, .auto, fs, 16.0, 1.0, &opts, .end)
	assert empty.glyphs.len == 0
}

fn test_hit_test_on_laid_out_line() {
	ctx := new_test_context()
	fs := new_test_font_set()
	line := layout_paragraph(ctx, 'hello'.runes(), .auto, fs, 16.0)
	g := line.glyphs[2]
	// A point in a glyph's left half names the caret in front of it: slot 2,
	// which is caret index 1 trailing. The right half names slot 3, caret
	// index 2 trailing.
	left := line.hit_test(g.x + g.advance * 0.25, 0)
	assert left.index == 1
	assert left.trailing
	assert near(left.x, line.glyphs[2].x)
	right := line.hit_test(g.x + g.advance * 0.75, 0)
	assert right.index == 2
	assert right.trailing
	assert near(right.x, line.glyphs[3].x)
	before := line.hit_test(-100, 0)
	assert before.index == 0
	assert !before.trailing
	after := line.hit_test(1e6, 0)
	assert after.index == 4
	assert after.trailing
	assert near(after.x, line.width)
	// The cross axis is ignored on a horizontal line.
	same := line.hit_test(g.x + g.advance * 0.25, 1e6)
	assert same.index == left.index
	assert same.trailing == left.trailing
}

fn test_caret_xy_on_laid_out_line() {
	ctx := new_test_context()
	fs := new_test_font_set()
	line := layout_paragraph(ctx, 'hello'.runes(), .auto, fs, 16.0)
	x0, y0 := line.caret_xy(0)
	assert x0 == 0
	assert y0 == 0
	x1, _ := line.caret_xy(1)
	assert near(x1, line.glyphs[1].x)
	xe, _ := line.caret_xy(5)
	assert near(xe, line.width)
	// Positions past the ends clamp to them.
	xn, _ := line.caret_xy(-3)
	assert near(xn, 0)
	xp, _ := line.caret_xy(99)
	assert near(xp, line.width)
}

fn test_selection_rects_on_laid_out_line() {
	ctx := new_test_context()
	fs := new_test_font_set()
	line := layout_paragraph(ctx, 'hello'.runes(), .auto, fs, 16.0)
	rects := line.selection_rects(1, 3)
	assert rects.len == 1
	r := rects[0]
	assert near(r.x, line.glyphs[1].x)
	assert near(r.w, line.glyphs[1].advance + line.glyphs[2].advance)
	assert near(r.y, -line.ascent)
	assert near(r.h, line.ascent + line.descent)
	// The range is half-open and normalized: reverse it and get the same.
	assert line.selection_rects(3, 1) == rects
	// An empty range highlights nothing.
	assert line.selection_rects(2, 2).len == 0
}
