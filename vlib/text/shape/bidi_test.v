module shape

import text.ucd

// bidi_test drives the UAX#9 paragraph resolver on short strings whose
// resolution is worked out by hand from the rules, so each pin is the
// algorithm's answer and not this implementation's.

fn bidi_props() &ucd.Properties {
	return ucd.new_properties()
}

fn test_ascii_fast_path() {
	p := bidi_props()
	r := resolve_paragraph(p, 'abc'.runes(), .auto)
	assert r.paragraph_level == 0
	assert r.levels == [u8(0), 0, 0]
	assert r.visible == [true, true, true]
	assert r.visual_order == [0, 1, 2]
	assert r.isolating_sequences == 1
	assert r.sequences == [[0, 1, 2]]
	// A forced LTR base takes the same path.
	r2 := resolve_paragraph(p, 'abc'.runes(), .ltr)
	assert r2.levels == [u8(0), 0, 0]
}

fn test_ascii_in_rtl_paragraph() {
	p := bidi_props()
	// At paragraph level 1 every L takes level 2 (I2), and L2's reversals at
	// level 2 and then level 1 cancel out, so the visual order is unchanged.
	r := resolve_paragraph(p, 'abc'.runes(), .rtl)
	assert r.paragraph_level == 1
	assert r.levels == [u8(2), 2, 2]
	assert r.visual_order == [0, 1, 2]
}

fn test_empty_paragraph() {
	p := bidi_props()
	r := resolve_paragraph(p, []rune{}, .auto)
	assert r.levels.len == 0
	assert r.visible.len == 0
	assert r.visual_order.len == 0
	assert r.isolating_sequences == 0
}

fn test_single_hebrew_letter() {
	p := bidi_props()
	r := resolve_paragraph(p, [rune(0x5D0)], .auto)
	assert r.paragraph_level == 1
	assert r.levels == [u8(1)]
	assert r.visual_order == [0]
}

fn test_mixed_direction_reversal() {
	p := bidi_props()
	cps := [rune(0x61), rune(0x62), rune(0x63), rune(0x5D0), rune(0x5D1), rune(0x64)]
	r := resolve_paragraph(p, cps, .auto)
	assert r.paragraph_level == 0
	// The two Hebrew letters resolve to level 1 and are reversed as a run.
	assert r.levels == [u8(0), 0, 0, 1, 1, 0]
	assert r.visual_order == [0, 1, 2, 4, 3, 5]
}

fn test_digits_in_rtl_paragraph() {
	p := bidi_props()
	cps := [rune(0x5D0), rune(0x5D1), rune(0x31), rune(0x32)]
	r := resolve_paragraph(p, cps, .auto)
	assert r.paragraph_level == 1
	// European digits at an odd level take level 2 (I2), then L2 reverses
	// them as a run and the whole line after that.
	assert r.levels == [u8(1), 1, 2, 2]
	assert r.visual_order == [2, 3, 1, 0]
}

fn test_visible_marks_removed_characters() {
	p := bidi_props()
	// U+200B ZERO WIDTH SPACE has bidi class BN, which X9 removes.
	r := resolve_paragraph(p, [rune(0x61), rune(0x200B), rune(0x62)], .auto)
	assert r.visible == [true, false, true]
	assert r.visual_order == [0, 2]
}

fn test_explicit_embedding_and_pdf() {
	p := bidi_props()
	// RLE 'a' PDF: the embedding control is removed, a is at level 1 and so
	// takes level 2 as an L, and the pop is removed too.
	r := resolve_paragraph(p, [rune(0x202B), rune(0x61), rune(0x202C)], .auto)
	assert r.visible == [false, true, false]
	assert r.levels == [u8(0), 2, 1]
	assert r.visual_order == [1]
}

fn test_override_forces_class() {
	p := bidi_props()
	// RLO overrides the L to R, so it stays at the odd level.
	r := resolve_paragraph(p, [rune(0x202E), rune(0x61), rune(0x202C)], .auto)
	assert r.visible == [false, true, false]
	assert r.levels[1] == u8(1)
}

fn test_isolating_run_sequences_link_initiator_and_pdi() {
	p := bidi_props()
	// a RLI Hebrew PDI b: the RLI's run links to the run starting at its PDI,
	// so the sequence is a, RLI, PDI, b and the isolated Hebrew is its own.
	cps := [rune(0x61), rune(0x2067), rune(0x5D0), rune(0x2069), rune(0x62)]
	r := resolve_paragraph(p, cps, .auto)
	assert r.isolating_sequences == 2
	assert r.sequences == [[0, 1, 3, 4], [2]]
}

fn test_first_strong_direction_skips_isolates() {
	p := bidi_props()
	// The Hebrew inside the isolate does not decide the paragraph: the scan
	// skips the whole isolate, finds nothing strong after it, and defaults to
	// LTR.
	cps := [rune(0x2066), rune(0x5D0), rune(0x2069)]
	assert first_strong_direction(p, cps, 0, cps.len) == .ltr
	// With no strong character at all the default is LTR.
	assert first_strong_direction(p, [rune(0x31), rune(0x20)], 0, 2) == .ltr
}

fn test_matching_pdi() {
	p := bidi_props()
	// Nested isolates: the outer RLI's PDI is the last one.
	nested := [rune(0x2067), rune(0x2066), rune(0x2069), rune(0x2069)]
	assert matching_pdi(p, nested, 1, nested.len) == 4
	// An unmatched isolate initiator runs to the end.
	assert matching_pdi(p, [rune(0x2066), rune(0x61)], 1, 2) == 2
}

fn test_overflow_embedding_is_capped() {
	p := bidi_props()
	mut cps := []rune{len: 130, init: rune(0x202B)}
	cps << rune(0x61)
	r := resolve_paragraph(p, cps, .ltr)
	// Levels climb by two per embedding to the 125 limit; further controls
	// overflow and the letter sits at the deepest accepted level. It is an L
	// at an odd level, so I2 raises it once more to 126.
	assert r.levels[130] == u8(bidi_max_depth + 1)
	assert r.visible[130]
	assert r.levels.len == 131
}

fn test_is_bidi_ascii() {
	assert is_bidi_ascii('abc\t'.runes())
	assert !is_bidi_ascii([rune(0x7F)])
	assert !is_bidi_ascii([rune(0x01)])
	assert !is_bidi_ascii([rune(0x200B)])
}

fn test_least_greater() {
	assert least_greater(0, true) == 1
	assert least_greater(0, false) == 2
	assert least_greater(1, true) == 3
	assert least_greater(1, false) == 2
	assert least_greater(2, false) == 4
}

fn test_level_direction_and_max_depth() {
	assert level_direction(0) == .l
	assert level_direction(1) == .r
	assert bidi_max_depth == 125
}

fn test_visual_string() {
	b := BidiResult{
		visual_order: [1, 0]
	}
	cps := [rune(0x5D0), rune(0x5D1)]
	assert b.visual_string(cps) == '${rune(0x5D1)}${rune(0x5D0)}'
	// Indices outside the text are skipped rather than panicking.
	b2 := BidiResult{
		visual_order: [0, 5]
	}
	assert b2.visual_string([rune(0x41)]) == 'A'
}
