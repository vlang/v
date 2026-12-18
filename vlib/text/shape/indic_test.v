module shape

// indic_test pins the syllable machine on Devanagari sequences whose
// segmentation and reordering are the ones the Unicode Indic shaping
// guidance describes, written out codepoint by codepoint.

const indic_ka = 0x915
const indic_ra = 0x930
const indic_ssa = 0x937
const indic_i = 0x93F
const indic_nukta = 0x93C
const indic_halant = 0x94D
const indic_zwj = 0x200D

fn test_indic_enum_ordinals_match_generated_tables() {
	// The ordinals are the contract with the generator text, so pin them.
	assert int(IndicSyllabic.other) == 0
	assert int(IndicSyllabic.consonant) == 5
	assert int(IndicSyllabic.vowel_dependent) == 35
	assert int(IndicSyllabic.vowel_independent) == 36
	assert int(IndicPositional.not_applicable) == 0
	assert int(IndicPositional.left) == 4
	assert int(IndicPositional.visual_order_left) == 15
}

fn test_indic_syllabic_of() {
	ranges := indic_syllabic_ranges()
	assert ranges.len > 0
	assert indic_syllabic_of(ranges, rune(indic_ka)) == .consonant
	assert indic_syllabic_of(ranges, rune(indic_halant)) == .virama
	assert indic_syllabic_of(ranges, rune(indic_i)) == .vowel_dependent
	assert indic_syllabic_of(ranges, rune(indic_nukta)) == .nukta
	assert indic_syllabic_of(ranges, rune(indic_zwj)) == .joiner
	assert indic_syllabic_of(ranges, rune(0x200C)) == .non_joiner
	// An unlisted codepoint is Other, the UCD missing default.
	assert indic_syllabic_of(ranges, rune(0x41)) == .other
}

fn test_indic_positional_of() {
	ranges := indic_positional_ranges()
	assert ranges.len > 0
	assert indic_positional_of(ranges, rune(indic_i)) == .left
	assert indic_positional_of(ranges, rune(indic_halant)) == .bottom
	// An unlisted codepoint is Not_Applicable.
	assert indic_positional_of(ranges, rune(0x41)) == .not_applicable
}

fn test_segment_single_consonant() {
	syllables := segment_indic_syllables([rune(indic_ka)])
	assert syllables.len == 1
	assert syllables[0].start == 0
	assert syllables[0].end == 1
}

fn test_segment_two_consonants_split() {
	syllables := segment_indic_syllables([rune(indic_ka), rune(indic_ka)])
	assert syllables.len == 2
	assert syllables[0].start == 0 && syllables[0].end == 1
	assert syllables[1].start == 1 && syllables[1].end == 2
}

fn test_segment_conjunct_stays_together() {
	syllables := segment_indic_syllables([rune(indic_ka), rune(indic_halant), rune(indic_ka)])
	assert syllables.len == 1
	assert syllables[0].start == 0 && syllables[0].end == 3
}

fn test_segment_matra_attaches() {
	syllables := segment_indic_syllables([rune(indic_ka), rune(indic_i)])
	assert syllables.len == 1
	assert syllables[0].end == 2
}

fn test_segment_leading_attacher_forms_own_syllable() {
	// A leading matra with nothing to attach to still tiles the run.
	syllables := segment_indic_syllables([rune(indic_i), rune(indic_ka)])
	assert syllables.len == 2
	assert syllables[0].start == 0 && syllables[0].end == 1
	assert syllables[1].start == 1 && syllables[1].end == 2
}

fn test_segment_halant_before_consonant_extends() {
	// A consonant reached through a halant is the second half of a conjunct,
	// even when the halant is the first character.
	syllables := segment_indic_syllables([rune(indic_halant), rune(indic_ka)])
	assert syllables.len == 1
	assert syllables[0].end == 2
}

fn test_segment_nukta_and_joiner_are_fillers() {
	one := segment_indic_syllables([rune(indic_ka), rune(indic_nukta), rune(indic_halant),
		rune(indic_ka)])
	assert one.len == 1 && one[0].end == 4
	two := segment_indic_syllables([rune(indic_ka), rune(indic_halant), rune(indic_zwj),
		rune(indic_ka)])
	assert two.len == 1 && two[0].end == 4
}

fn test_segment_empty() {
	assert segment_indic_syllables([]rune{}).len == 0
}

fn test_reorder_pre_base_matra() {
	// The matra sits after its consonant logically and before it visually.
	assert reorder_indic([rune(indic_ka), rune(indic_i)]) == [rune(indic_i), rune(indic_ka)]
	// A matra with no consonant in front of it is not moved.
	assert reorder_indic([rune(indic_i), rune(indic_ka)]) == [rune(indic_i), rune(indic_ka)]
	assert reorder_indic([rune(indic_ka)]) == [rune(indic_ka)]
	assert reorder_indic([]rune{}).len == 0
}

fn test_reorder_pre_base_matra_over_conjunct() {
	// KA + halant + I + KA: the matra moves ahead of the first consonant.
	out := reorder_indic([rune(indic_ka), rune(indic_halant), rune(indic_i), rune(indic_ka)])
	assert out == [rune(indic_i), rune(indic_ka), rune(indic_halant), rune(indic_ka)]
}

fn test_reorder_repha_to_end() {
	// RA + halant opens the syllable; the pair draws after everything else.
	assert reorder_indic([rune(indic_ra), rune(indic_halant), rune(indic_ka)]) == [
		rune(indic_ka),
		rune(indic_ra),
		rune(indic_halant),
	]
}

fn test_reorder_repha_and_matra() {
	// The matra moves before the consonant and the repha moves to the end.
	out := reorder_indic([rune(indic_ra), rune(indic_halant), rune(indic_ka), rune(indic_i)])
	assert out == [rune(indic_i), rune(indic_ka), rune(indic_ra), rune(indic_halant)]
}

fn test_reorder_indic_mapped_identity() {
	out, map_ := reorder_indic_mapped([rune(0x41), rune(0x42)])
	assert out == [rune(0x41), rune(0x42)]
	assert map_ == [0, 1]
	empty, empty_map := reorder_indic_mapped([]rune{})
	assert empty.len == 0 && empty_map.len == 0
}

fn test_reorder_indic_mapped_permutation() {
	out, map_ := reorder_indic_mapped([rune(indic_ka), rune(indic_i)])
	assert out == [rune(indic_i), rune(indic_ka)]
	// map[new] is the input index the codepoint at new came from.
	assert map_ == [1, 0]
}

fn test_reorder_indic_mapped_with_shared_tables() {
	syl := indic_syllabic_ranges()
	pos := indic_positional_ranges()
	cps := [rune(indic_ka), rune(indic_i), rune(0x41)]
	out, map_ := reorder_indic_mapped_with(syl, pos, cps)
	assert out == [rune(indic_i), rune(indic_ka), rune(0x41)]
	assert map_ == [1, 0, 2]
}

fn test_find_indic_conjuncts() {
	found := find_indic_conjuncts([rune(indic_ka), rune(indic_halant), rune(indic_ssa)])
	assert found.len == 1
	assert found[0].start == 0 && found[0].end == 3
}

fn test_find_indic_conjuncts_skips_nukta() {
	found := find_indic_conjuncts([rune(indic_ka), rune(indic_nukta), rune(indic_halant),
		rune(indic_ka)])
	assert found.len == 1 && found[0].end == 4
}

fn test_find_indic_conjuncts_skips_joiner() {
	found := find_indic_conjuncts([rune(indic_ka), rune(indic_halant), rune(indic_zwj), rune(indic_ka)])
	assert found.len == 1 && found[0].end == 4
}

fn test_find_indic_conjuncts_chain() {
	found := find_indic_conjuncts([rune(indic_ka), rune(indic_halant), rune(indic_ssa),
		rune(indic_halant), rune(indic_ka)])
	assert found.len == 1
	assert found[0].start == 0 && found[0].end == 5
}

fn test_find_indic_conjuncts_none_for_lone_halant() {
	// An explicit halant showing as itself is not a fusion.
	assert find_indic_conjuncts([rune(indic_ka), rune(indic_halant)]).len == 0
	assert find_indic_conjuncts([rune(indic_ka), rune(indic_ka)]).len == 0
}

fn test_find_indic_conjuncts_inside_text() {
	found := find_indic_conjuncts([rune(0x41), rune(indic_ka), rune(indic_halant), rune(indic_ka),
		rune(0x42)])
	assert found.len == 1
	assert found[0].start == 1 && found[0].end == 4
}
