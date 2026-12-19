module layout

import text.shape

// Grapheme pins: the ASCII fast path against the full walk, then one case per
// rule family, with the break-fix knob neutered to show it moves the answer.

fn grapheme_context() &shape.Context {
	return shape.new_context()
}

// grapheme_cps builds runes from code points so the source stays ASCII.
fn grapheme_cps(values []int) []rune {
	mut out := []rune{cap: values.len}
	for v in values {
		out << rune(v)
	}
	return out
}

fn grapheme_decisions(values []int, opt GraphemeOpts) []bool {
	return grapheme_breaks(grapheme_context(), grapheme_cps(values), opt)
}

fn test_grapheme_ascii_fast_path() {
	assert grapheme_decisions([0x68, 0x65, 0x6C, 0x6C, 0x6F], GraphemeOpts{}) == [
		true,
		true,
		true,
		true,
		true,
		true,
	]
	// On ASCII there is no Extend or ZWJ, so the knob is inert.
	assert grapheme_decisions([0x68, 0x65], GraphemeOpts{}) == grapheme_decisions([
		0x68,
		0x65,
	],
		GraphemeOpts{
			skip_gb9: true
		})
	// CR and LF are one break, not two.
	assert grapheme_decisions([0x0D, 0x0A], GraphemeOpts{}) == [true, false, true]
	// No text still has the one boundary.
	assert grapheme_decisions([], GraphemeOpts{}) == [true]
}

fn test_grapheme_combining_mark_holds() {
	// a, combining acute, b.
	assert grapheme_decisions([0x61, 0x301, 0x62], GraphemeOpts{}) == [true, false, true, true]
	// Neutering GB9 parts the mark from its base.
	assert grapheme_decisions([0x61, 0x301, 0x62], GraphemeOpts{
		skip_gb9: true
	}) == [true, true, true, true]
}

fn test_grapheme_emoji() {
	// Woman, ZWJ, woman: GB9 holds the joiner and GB11 the pictograph after it.
	assert grapheme_decisions([0x1F469, 0x200D, 0x1F469], GraphemeOpts{}) == [true, false, false,
		true]
	// Woman, skin tone: GB10 holds the modifier to its base.
	assert grapheme_decisions([0x1F469, 0x1F3FD], GraphemeOpts{}) == [true, false, true]
	// Three regional indicators: one pair then a break.
	assert grapheme_decisions([0x1F1E6, 0x1F1E7, 0x1F1E8], GraphemeOpts{}) == [true, false, true,
		true]
}

fn test_grapheme_emoji_modifier_via_gb10() {
	// GB9 holds an emoji modifier (it is Extend) before GB10 is ever asked,
	// so neutering GB9 is what puts the modifier rule on the spot: the base
	// still holds it, and a plain letter does not.
	assert grapheme_decisions([0x1F469, 0x1F3FD], GraphemeOpts{
		skip_gb9: true
	}) == [true, false, true]
	assert grapheme_decisions([0x61, 0x1F3FD], GraphemeOpts{
		skip_gb9: true
	}) == [true, true, true]
}

fn test_grapheme_hangul() {
	// Jamo L, V, T conjoin into one syllable.
	assert grapheme_decisions([0x1100, 0x1161, 0x11A8], GraphemeOpts{}) == [true, false, false,
		true]
	// Two precomposed syllables are two clusters.
	assert grapheme_decisions([0xAC00, 0xAC01], GraphemeOpts{}) == [true, true, true]
}

fn test_grapheme_marks_and_prepend() {
	// Devanagari ka plus its spacing vowel sign: GB9a holds.
	assert grapheme_decisions([0x0915, 0x093E], GraphemeOpts{}) == [true, false, true]
	// A prepended concatenation mark holds what follows it: GB9b.
	assert grapheme_decisions([0x0600, 0x31], GraphemeOpts{}) == [true, false, true]
	// Controls break on both sides.
	assert grapheme_decisions([0x61, 0x01, 0x62], GraphemeOpts{}) == [true, true, true, true]
}

fn test_grapheme_indic_conjunct_holds() {
	// Devanagari ka, virama, ka: the virama links the second consonant to the
	// first, so the conjunct is one cluster (GB9c).
	assert grapheme_decisions([0x0915, 0x094D, 0x0915], GraphemeOpts{}) == [true, false, false,
		true]
}

fn test_grapheme_one_decision_per_boundary() {
	values := [0x61, 0x301, 0x20, 0x1F469, 0x200D, 0x1F469, 0x0D, 0x0A]
	got := grapheme_decisions(values, GraphemeOpts{})
	assert got.len == values.len + 1
	assert got[0]
	assert got[got.len - 1]
}
