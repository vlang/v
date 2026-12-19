module layout

import text.shape
import text.ucd

// Line-breaking pins: the class-list helpers as tables, then exact opportunity
// lists for ASCII shapes that exercise each rule family, then the slicing and
// measurement helpers on hand-built lines.

fn lb_context() &shape.Context {
	return shape.new_context()
}

// lb_cps builds runes from code points so the source stays ASCII.
fn lb_cps(values []int) []rune {
	mut out := []rune{cap: values.len}
	for v in values {
		out << rune(v)
	}
	return out
}

// lb_starts is the break positions of text, in order.
fn lb_starts(ctx &shape.Context, values []int) []int {
	mut out := []int{}
	for o in break_opportunities(ctx, lb_cps(values), true) {
		out << o.start
	}
	return out
}

// lb_glyph is one glyph with a cluster and an advance, for the helpers that
// measure a line without a font.
fn lb_glyph(cluster int, advance f64) shape.Glyph {
	return shape.Glyph{
		cluster: cluster
		advance: advance
	}
}

// lb_placed_glyph is lb_glyph with an x, for the slicing helpers.
fn lb_placed_glyph(cluster int, x f64, advance f64) shape.Glyph {
	return shape.Glyph{
		cluster: cluster
		x:       x
		advance: advance
	}
}

// lb_column_glyph is lb_glyph with a y, for the column slice.
fn lb_column_glyph(cluster int, y f64, advance f64) shape.Glyph {
	return shape.Glyph{
		cluster: cluster
		y:       y
		advance: advance
	}
}

fn test_enum_ordinals() {
	assert int(BreakKind.no) == 0
	assert int(BreakKind.allowed) == 1
	assert int(BreakKind.mandatory) == 2
	assert int(WrapMode.word) == 0
	assert int(WrapMode.char) == 1
	assert int(WrapMode.word_char) == 2
	assert int(EllipsizeMode.none) == 0
	assert int(EllipsizeMode.start) == 1
	assert int(EllipsizeMode.middle) == 2
	assert int(EllipsizeMode.end) == 3
}

fn test_class_list_helpers() {
	assert is_markish(.cm)
	assert !is_markish(.al)
	assert !is_markish(.ak)
	assert !is_markish(.h2)
	assert !is_markish(.zwj)
	assert is_space_or_mark(.sp)
	assert is_space_or_mark(.cm)
	assert !is_space_or_mark(.al)
	assert is_mandatory_break(.lf)
	assert is_mandatory_break(.bk)
	assert is_mandatory_break(.cr)
	assert is_mandatory_break(.nl)
	assert !is_mandatory_break(.sp)
	assert is_prohibited_start(.cl)
	assert is_prohibited_start(.cp)
	assert is_prohibited_start(.ex)
	assert is_prohibited_start(.insp)
	assert is_prohibited_start(.sy)
	assert !is_prohibited_start(.al)
	assert is_prohibited_start_after_space(.qu)
	assert is_prohibited_start_after_space(.ba)
	assert is_prohibited_start_after_space(.hh)
	assert is_prohibited_start_after_space(.hy)
	assert is_prohibited_start_after_space(.ns)
	assert is_prohibited_start_after_space(ucd.infx)
	assert !is_prohibited_start_after_space(.al)
	assert is_prohibited_end(.op)
	assert is_prohibited_end(.qu)
	assert is_prohibited_end(.bb)
	assert !is_prohibited_end(.ex)
	assert !is_prohibited_end(.hy)
	assert !is_prohibited_end(.insp)
}

fn test_clamp_index() {
	assert clamp_index(-5, 10) == 0
	assert clamp_index(0, 10) == 0
	assert clamp_index(9, 10) == 9
	assert clamp_index(10, 10) == 9
	assert clamp_index(100, 10) == 9
	assert clamp_index(0, 0) == -1
}

fn test_run_origin() {
	classes := [ucd.LineBreakClass.al, .sp, .sp, .al]
	assert run_origin(classes, 3) == 0
	assert run_origin(classes, 1) == 0
	assert run_origin(classes, 0) == -1
	// Marks are part of the run a quotation mark holds.
	with_mark := [ucd.LineBreakClass.qu, .sp, .cm, .al]
	assert run_origin(with_mark, 3) == 0
	// A run reaching the start hangs on nothing.
	all_space := [ucd.LineBreakClass.sp, .sp]
	assert run_origin(all_space, 2) == -1
}

fn test_is_mandatory_break_at() {
	classes := [ucd.LineBreakClass.al, .lf, .al]
	assert is_mandatory_break_at(classes, 2, 3, true)
	assert !is_mandatory_break_at(classes, 2, 3, false)
	assert !is_mandatory_break_at(classes, 0, 3, true)
	assert !is_mandatory_break_at(classes, 4, 3, true)
	assert !is_mandatory_break_at(classes, 1, 3, true)
	for c in [ucd.LineBreakClass.lf, .bk, .cr, .nl] {
		assert is_mandatory_break_at([c], 1, 1, true)
	}
}

// lb_one returns a one-entry class list, for the effective_class pins.
fn lb_one(c ucd.LineBreakClass) []ucd.LineBreakClass {
	return [c]
}

fn test_effective_class_resolutions() {
	ctx := lb_context()
	sa := ucd.sa_mark_ranges()
	empty_classes := []ucd.LineBreakClass{}
	// A joiner always folds to a combining mark.
	assert effective_class(sa, [rune(0x200D)], 0, empty_classes, lb_one(.zwj)) == .cm
	// LB1 resolutions.
	assert effective_class(sa, [rune(0x61)], 0, empty_classes, lb_one(.ai)) == .al
	assert effective_class(sa, [rune(0x61)], 0, empty_classes, lb_one(.xx)) == .al
	assert effective_class(sa, [rune(0x61)], 0, empty_classes, lb_one(.cj)) == .ns
	assert effective_class(sa, [rune(0x61)], 0, empty_classes, lb_one(.al)) == .al
	// A mark after a character is a combining mark.
	assert effective_class(sa, [rune(0x61), rune(0x301)], 1, empty_classes, [
		ucd.LineBreakClass.al,
		.cm,
	]) == .cm
	// SA resolves by whether the character is a mark, and only after something:
	// an SA mark attaches, an SA letter stays a letter, and a leading SA mark
	// has nothing to attach to.
	assert effective_class(sa, [rune(0x61), rune(0x0E31)], 1, empty_classes, [
		ucd.LineBreakClass.al,
		.sa,
	]) == .cm
	assert effective_class(sa, [rune(0x61), rune(0x0E01)], 1, empty_classes, [
		ucd.LineBreakClass.al,
		.sa,
	]) == .al
	assert effective_class(sa, [rune(0x0E31)], 0, empty_classes, lb_one(.sa)) == .al
}

fn test_break_opportunities_basics() {
	ctx := lb_context()
	assert break_opportunities(ctx, []rune{}, true).len == 0
	ops := break_opportunities(ctx, 'a b'.runes(), true)
	assert ops.len == 2
	assert ops[0].start == 2
	assert !ops[0].is_mandatory
	assert !ops[0].hyphen
	assert ops[1].start == 3
	assert !ops[1].is_mandatory
	// A newline is a mandatory break, and the paragraph end follows it.
	lines := break_opportunities(ctx, 'a\nb'.runes(), true)
	assert lines.len == 2
	assert lines[0].start == 2
	assert lines[0].is_mandatory
	assert lines[1].start == 3
	assert !lines[1].is_mandatory
	// Measuring a single line treats the newline as a space: no mandatory flag.
	measured := break_opportunities(ctx, 'a\nb'.runes(), false)
	assert measured.len == 2
	assert !measured[0].is_mandatory
	// CRLF is one break, after the pair.
	crlf := break_opportunities(ctx, 'a\r\nb'.runes(), true)
	assert crlf[0].start == 3
	assert crlf[0].is_mandatory
	// Positions strictly increase.
	mut prev := 0
	for o in break_opportunities(ctx, 'one two three'.runes(), true) {
		assert o.start > prev
		prev = o.start
	}
}

fn test_break_opportunities_zero_width_space() {
	ctx := lb_context()
	// A zero width space is a break of its own.
	assert lb_starts(ctx, [0x61, 0x200B, 0x62]) == [2, 3]
	// A space in front of it does not take the break away.
	assert lb_starts(ctx, [0x61, 0x20, 0x200B, 0x62]) == [3, 4]
}

fn test_break_opportunities_numeric_and_hyphen() {
	ctx := lb_context()
	// Digits and letters hold together: no opportunity inside "H2O" or "3.14".
	assert lb_starts(ctx, [0x48, 0x32, 0x4F]) == [3]
	assert lb_starts(ctx, [0x33, 0x2E, 0x31, 0x34]) == [4]
	// A hyphen after a letter allows a break after it.
	assert lb_starts(ctx, [0x61, 0x2D, 0x62]) == [2, 3]
}

fn test_break_kind_direct() {
	quote := ucd.quote_ranges()
	ea := ucd.east_asian_ranges()
	eu := ucd.ep_unassigned_ranges()
	// A word joiner forbids a break on either side (LB11).
	wj := [ucd.LineBreakClass.al, .wj, .al]
	wjc := [rune(0x61), rune(0x2060), rune(0x62)]
	assert break_kind(wjc, wj, quote, ea, eu, false, false, 0, wj) == .no
	assert break_kind(wjc, wj, quote, ea, eu, false, false, 1, wj) == .no
	// A mandatory break is its own kind.
	lf := [ucd.LineBreakClass.lf, .al]
	assert break_kind([rune(0x0A), rune(0x61)], lf, quote, ea, eu, false, false, 0, lf) == .mandatory
	// A hard break may not be broken before.
	before_lf := [ucd.LineBreakClass.al, .lf]
	assert break_kind([rune(0x61), rune(0x0A)], before_lf, quote, ea, eu, false, false, 0,
		before_lf) == .no
	// CRLF is one break, not two.
	crlf := [ucd.LineBreakClass.cr, .lf]
	assert break_kind([rune(0x0D), rune(0x0A)], crlf, quote, ea, eu, false, false, 0, crlf) == .no
	// Two letters hold by LB28.
	letters := [ucd.LineBreakClass.al, .al]
	assert break_kind([rune(0x61), rune(0x62)], letters, quote, ea, eu, false, false, 0,
		letters) == .no
	// A hyphen that does not start a word allows a break after it.
	hy := [ucd.LineBreakClass.al, .hy, .al]
	assert break_kind([rune(0x61), rune(0x2D), rune(0x62)], hy, quote, ea, eu, false, false, 1,
		hy) == .allowed
	// A word-initial hyphen holds the letter after it (LB20a).
	initial := [ucd.LineBreakClass.hy, .al]
	assert break_kind([rune(0x2D), rune(0x61)], initial, quote, ea, eu, false, false, 0,
		initial) == .no
}

fn test_is_break_after_hyphen_break() {
	ctx := lb_context()
	cps := 'ab-\n\ncd'.runes()
	classes := [ucd.LineBreakClass.al, .al, .hy, .lf, .lf, .al, .al]
	// The hyphen ends a broken word when a mandatory break follows the
	// right-hand character.
	assert is_break_after_hyphen_break(ctx.properties, cps, classes, 3)
	assert !is_break_after_hyphen_break(ctx.properties, cps, classes, 2)
	assert !is_break_after_hyphen_break(ctx.properties, cps, classes, 1)
	assert !is_break_after_hyphen_break(ctx.properties, cps, classes, 4)
}

fn test_ops_for_mode() {
	ctx := lb_context()
	cps := 'abcdef'.runes()
	base := [BreakOpportunity{
		start:  3
		hyphen: true
	}, BreakOpportunity{
		start: 6
	}]
	// Word mode passes the policy through untouched.
	assert ops_for_mode(ctx, cps, base, .word) == base
	// word_char strips hyphen points.
	word_char := ops_for_mode(ctx, cps, base, .word_char)
	assert word_char.len == 1
	assert word_char[0].start == 6
	// char adds a break before every splittable character.
	char_ops := ops_for_mode(ctx, cps, base, .char)
	mut starts := []int{}
	for o in char_ops {
		starts << o.start
	}
	assert starts == [1, 2, 3, 4, 5, 6]
	// A policy entry wins a shared start, keeping its mandatory flag.
	mandatory := [BreakOpportunity{
		start:        3
		is_mandatory: true
	}]
	mchar := ops_for_mode(ctx, cps, mandatory, .char)
	mut mstarts := []int{}
	mut saw_mandatory := false
	for o in mchar {
		mstarts << o.start
		if o.start == 3 && o.is_mandatory {
			saw_mandatory = true
		}
	}
	assert mstarts == [1, 2, 3, 4, 5]
	assert saw_mandatory
}

fn test_char_break_allowed() {
	ctx := lb_context()
	assert char_break_allowed(ctx.properties, 'ab'.runes(), 0)
	assert char_break_allowed(ctx.properties, 'ab'.runes(), 2)
	assert char_break_allowed(ctx.properties, 'ab'.runes(), 1)
	// A mark rides its base, a joiner joins, and a CRLF is one break.
	assert !char_break_allowed(ctx.properties, lb_cps([0x61, 0x301]), 1)
	assert !char_break_allowed(ctx.properties, lb_cps([0x61, 0x200D]), 1)
	assert !char_break_allowed(ctx.properties, lb_cps([0x0D, 0x0A]), 1)
}

fn test_last_char_fit() {
	ctx := lb_context()
	cps := 'abc'.runes()
	full := Line{
		glyphs: [lb_glyph(0, 10), lb_glyph(1, 10), lb_glyph(2, 10)]
	}
	// 25 pixels fit two characters; the stop itself always counts.
	assert last_char_fit(ctx, full, cps, 0, 3, 25.0) == 2
	// Nothing fits: one character is taken anyway so the loop progresses.
	assert last_char_fit(ctx, full, cps, 0, 3, 5.0) == 1
	// A mark may not be separated, so the fallback carries it.
	marked := Line{
		glyphs: [lb_glyph(0, 10), lb_glyph(1, 0), lb_glyph(2, 10)]
	}
	assert last_char_fit(ctx, marked, lb_cps([0x61, 0x301, 0x62]), 0, 3, 0.1) == 2
}

fn test_emit_char_splits() {
	ctx := lb_context()
	cps := 'abc'.runes()
	full := Line{
		glyphs: [lb_glyph(0, 10), lb_glyph(1, 10), lb_glyph(2, 10)]
	}
	mut out := []WrappedLine{}
	at := emit_char_splits(ctx, full, cps, 0, 3, 25.0, false, mut out)
	assert at == 2
	assert out.len == 1
	assert out[0].from == 0
	assert out[0].to == 2
}

fn test_width_of_range() {
	line := Line{
		glyphs: [lb_glyph(0, 10), lb_glyph(1, 5), lb_glyph(2, 7)]
	}
	assert width_of_range(line, 0, 2) == 15
	assert width_of_range(line, 1, 3) == 12
	assert width_of_range(line, 5, 6) == 0
}

fn test_slice_for_range() {
	line := Line{
		glyphs:      [lb_placed_glyph(0, 0, 10), lb_placed_glyph(1, 10, 10),
			lb_placed_glyph(2, 20, 10)]
		ascent:      8
		descent:     2
		line_height: 12
	}
	part := slice_for_range(line, 1, 3)
	assert part.glyphs.len == 2
	// The slice is rebased to its own left edge.
	assert part.glyphs[0].x == 0
	assert part.glyphs[1].x == 10
	assert part.width == 20
	assert part.ascent == 8
	assert part.descent == 2
	assert part.line_height == 12
	empty := slice_for_range(line, 3, 3)
	assert empty.glyphs.len == 0
	assert empty.width == 0
	// A right-to-left line keeps visual order and rebases from its first
	// (rightmost) glyph.
	rtl := Line{
		glyphs: [lb_placed_glyph(2, 0, 10), lb_placed_glyph(1, 10, 10), lb_placed_glyph(0, 20, 10)]
	}
	head := slice_for_range(rtl, 0, 2)
	assert head.glyphs.len == 2
	assert head.glyphs[0].cluster == 1
	assert head.glyphs[0].x == 0
	assert head.glyphs[1].cluster == 0
	assert head.glyphs[1].x == 10
}

fn test_slice_for_column() {
	line := Line{
		glyphs:      [lb_column_glyph(0, 0, 10), lb_column_glyph(1, 10, 10),
			lb_column_glyph(2, 20, 10)]
		width:       5
		line_height: 12
		vertical:    true
	}
	part := slice_for_column(line, 1, 3)
	assert part.vertical
	// The column width is the paragraph's: every column stacks by it.
	assert part.width == 5
	assert part.line_height == 12
	assert part.glyphs[0].y == 0
	assert part.glyphs[1].y == 10
	assert part.height == 20
	assert slice_for_column(line, 3, 5).height == 0
}

fn test_cluster_prefix() {
	line := Line{
		glyphs: [lb_glyph(0, 5), lb_glyph(1, 7), lb_glyph(2, 3)]
	}
	assert cluster_prefix(line, 3) == [0, 5, 12, 15]
	// Clusters outside the caller's text are skipped rather than trusted.
	bad := Line{
		glyphs: [lb_glyph(5, 100), lb_glyph(-1, 100), lb_glyph(0, 2)]
	}
	assert cluster_prefix(bad, 1) == [0, 2]
	assert cluster_prefix(line, 0) == [0]
}

fn test_segment_width() {
	ctx := lb_context()
	cps := 'ab '.runes()
	cum := [0.0, 5.0, 7.0, 10.0]
	// The trailing space is not content: a break falls after it.
	assert segment_width(ctx.properties, cps, cum, 0, 3) == 7
	assert segment_width(ctx.properties, cps, cum, 0, 2) == 7
	assert segment_width(ctx.properties, cps, cum, 0, 1) == 5
	// A segment of nothing but spaces has no width at all.
	assert segment_width(ctx.properties, cps, cum, 2, 3) == 0
}

fn test_is_line_end_space() {
	ctx := lb_context()
	assert is_line_end_space(ctx.properties, ` `)
	assert is_line_end_space(ctx.properties, `\n`)
	assert is_line_end_space(ctx.properties, `\r`)
	assert !is_line_end_space(ctx.properties, `a`)
}

// lb_has_break reports whether an opportunity falls at index at.
fn lb_has_break(ctx &shape.Context, values []int, at int) bool {
	for o in break_opportunities(ctx, lb_cps(values), true) {
		if o.start == at {
			return true
		}
	}
	return false
}

fn test_break_opportunities_rule_families() {
	ctx := lb_context()
	// A word joiner holds on both sides (LB11).
	assert !lb_has_break(ctx, [0x61, 0x2060, 0x62], 1)
	assert !lb_has_break(ctx, [0x61, 0x2060, 0x62], 2)
	// A joiner forbids a break after it (LB8a).
	assert !lb_has_break(ctx, [0x61, 0x200D, 0x62], 2)
	// Hangul jamo conjoin, and two syllables of one kind part (LB26/LB29).
	assert !lb_has_break(ctx, [0x1100, 0x1161], 1)
	assert !lb_has_break(ctx, [0xAC00, 0x11A8], 1)
	assert lb_has_break(ctx, [0x11A8, 0x1160], 1)
	assert lb_has_break(ctx, [0xAC00, 0xAC00], 1)
	assert lb_has_break(ctx, [0xAC01, 0xAC01], 1)
	// A numeric prefix or postfix holds the digits around it (LB25).
	assert !lb_has_break(ctx, [0x24, 0x31], 1)
	assert !lb_has_break(ctx, [0x31, 0x25], 1)
	assert !lb_has_break(ctx, [0x31, 0x2C, 0x30, 0x30, 0x30], 2)
	assert !lb_has_break(ctx, [0x28, 0x30, 0x2C, 0x31, 0x29, 0x2B], 5)
	// A bracket holds what follows it, and what precedes it (LB14/LB30).
	assert !lb_has_break(ctx, [0x28, 0x61], 1)
	assert !lb_has_break(ctx, [0x61, 0x28], 1)
	assert !lb_has_break(ctx, [0x29, 0x61], 1)
	// A space before a closing bracket does not free it (LB13).
	assert !lb_has_break(ctx, [0x61, 0x20, 0x29], 2)
	// A space before a decimal mark with a digit after it does break (LB15c).
	assert lb_has_break(ctx, [0x61, 0x20, 0x2E, 0x33], 2)
	// A contingency break character breaks on both sides (LB20).
	assert lb_has_break(ctx, [0xFFFC, 0x61], 1)
	assert lb_has_break(ctx, [0x61, 0xFFFC], 2)
	// A mark on a quotation mark does not break before a contingency (LB19).
	assert !lb_has_break(ctx, [0x22, 0x308, 0xFFFC], 2)
	// A quoted CJK word may break at a closing mark that ends a span over
	// wide text.
	assert lb_has_break(ctx, [0x201C, 0x5B66, 0x201D, 0x5B66], 3)
	// An opening mark holds a space run it started (LB15a).
	assert !lb_has_break(ctx, [0x201C, 0x20, 0x61], 2)
	// An opening parenthesis holds a space run (LB14).
	assert !lb_has_break(ctx, [0x28, 0x20, 0x61], 2)
	// A closing bracket holds to a nonstarter across a space (LB16).
	assert !lb_has_break(ctx, [0x5D, 0x20, 0x3005], 2)
	// An em dash holds to itself across a space (LB17).
	assert !lb_has_break(ctx, [0x2014, 0x20, 0x2014], 2)
	// Emoji base holds its modifier (LB30b).
	assert !lb_has_break(ctx, [0x270A, 0x1F3FB], 1)
	// A Hebrew letter holds the hyphen after it (LB21a).
	assert !lb_has_break(ctx, [0x05D5, 0x2D, 0x4D], 2)
	// An aksara pre-base holds the aksara after it, and a virama holds the
	// aksara after the whole conjunct (LB28a).
	assert !lb_has_break(ctx, [0x11003, 0x1B05], 1)
	assert !lb_has_break(ctx, [0x1B05, 0x1BF2], 1)
	assert !lb_has_break(ctx, [0x1B05, 0x1B44, 0x1B2B], 2)
	assert !lb_has_break(ctx, [0x1B05, 0x1B44, 0x308, 0x1B2B], 3)
	assert !lb_has_break(ctx, [0x25CC, 0x1B44, 0x1B2B], 2)
	// A solidus holds to a Hebrew letter (LB21b).
	assert !lb_has_break(ctx, [0x2F, 0x05D0], 1)
	// A letter and a digit hold in either order (LB28).
	assert !lb_has_break(ctx, [0x61, 0x31], 1)
	assert !lb_has_break(ctx, [0x31, 0x61], 1)
	// An infix separator holds the letter after it (LB29).
	assert !lb_has_break(ctx, [0x2C, 0x61], 1)
}

fn test_break_after_hyphen_before_mandatory() {
	ctx := lb_context()
	// The hyphen ends a word that was already broken when a mandatory break
	// follows the position after it.
	ops := break_opportunities(ctx, lb_cps([0x61, 0x62, 0x2D, 0x0A, 0x0A, 0x63]), true)
	mut found := false
	for o in ops {
		if o.start == 4 {
			found = true
			assert o.is_mandatory
		}
	}
	assert found
}
