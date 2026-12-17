module shape

// context_test covers the shared Context: the decoded tables every pass of
// the pipeline borrows, built once per text system.

fn test_new_context_decodes_tables() {
	ctx := new_context()
	assert ctx.properties.script_tag_of(rune(0x627)) == 'Arab'
	assert ctx.properties.bidi_class_of(rune(0x5D0)) == .r
	// The normalizer's own invariant check runs on the tables it decoded.
	assert ctx.normalizer.check_tables() == ''
	assert ctx.shaper.forms.len > 0
	assert ctx.shaper.ligatures.len > 0
	assert ctx.indic_syl_ranges.len > 0
	assert ctx.indic_pos_ranges.len > 0
}

fn test_context_normalize_nfd() {
	ctx := new_context()
	// U+00E9 is E plus a combining acute.
	assert ctx.normalize_nfd([rune(0xE9)]) == [rune(0x65), rune(0x301)]
	// ASCII is already decomposed.
	assert ctx.normalize_nfd('abc'.runes()) == 'abc'.runes()
	// U+AC00 splits into its Jamo.
	assert ctx.normalize_nfd([rune(0xAC00)]) == [rune(0x1100), rune(0x1161)]
}

fn test_context_shape_for_trace() {
	ctx := new_context()
	// Beh on its own is isolated.
	run := ctx.shape_for_trace([rune(0x628)])
	assert run.glyphs.len == 1
	assert run.glyphs[0].form == .isolated
	assert run.glyphs[0].cps == [rune(0xFE8F)]
	// The joining pass runs over the run: two letters get two shapes.
	pair := ctx.shape_for_trace([rune(0x628), rune(0x628)])
	assert pair.glyphs.len == 2
	assert pair.glyphs[0].form == .initial
	assert pair.glyphs[1].form == .final
	// ASCII takes the fast path.
	ascii := ctx.shape_for_trace('ab'.runes())
	assert ascii.glyphs.len == 2
	assert ascii.glyphs[0].script == 'Latn'
}
