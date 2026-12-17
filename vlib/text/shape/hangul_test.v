module shape

// Hangul conjoining-Jamo composition is arithmetic over the syllable block,
// so every expected value here is the UAX#15 formula written out: SBase plus
// (L * VCount + V) * TCount, plus T for the trailing consonant.
const hb_s_base = 0xAC00
const hb_l_base = 0x1100
const hb_v_base = 0x1161
const hb_t_base = 0x11A7

fn test_compose_hangul_lead_and_vowel() {
	assert compose_hangul(rune(hb_l_base), rune(hb_v_base)) == u32(hb_s_base)
	// The second vowel is one step along the V axis, which is one T cycle.
	assert compose_hangul(rune(hb_l_base), rune(hb_v_base + 1)) == u32(hb_s_base + 28)
	// The last lead and vowel land on the last LV syllable.
	assert compose_hangul(rune(hb_l_base + 18), rune(hb_v_base + 20)) == u32(hb_s_base + 11172 - 28)
}

fn test_compose_hangul_lv_and_trailing() {
	assert compose_hangul(rune(hb_s_base), rune(hb_t_base + 1)) == u32(hb_s_base + 1)
	assert compose_hangul(rune(hb_s_base), rune(hb_t_base + 27)) == u32(hb_s_base + 27)
}

fn test_compose_hangul_rejects_non_jamo() {
	// Two leads do not compose, nor a vowel as the second of a pair.
	assert compose_hangul(rune(hb_l_base), rune(hb_l_base)) == 0
	assert compose_hangul(rune(hb_l_base), 0x41) == 0
	// An LV syllable only takes a trailing consonant, not a vowel.
	assert compose_hangul(rune(hb_s_base), rune(hb_v_base)) == 0
	// An LVT syllable is not the base of another composition.
	assert compose_hangul(rune(hb_s_base + 1), rune(hb_t_base + 1)) == 0
	// A plain Latin pair composes to nothing.
	assert compose_hangul(0x41, 0x42) == 0
}

fn test_compose_hangul_runs_lv() {
	out, map_ := compose_hangul_runs([rune(hb_l_base), rune(hb_v_base)], [3, 4])
	assert out == [rune(hb_s_base)]
	// The syllable reports the first decomposed index, the one its cluster names.
	assert map_ == [3]
}

fn test_compose_hangul_runs_lvt() {
	out, map_ := compose_hangul_runs([rune(hb_l_base), rune(hb_v_base), rune(hb_t_base + 8)],
		[5, 6, 7])
	assert out == [rune(hb_s_base + 8)]
	assert map_ == [5]
}

fn test_compose_hangul_runs_passthrough() {
	// A lone lead, and a lead followed by a non-vowel, pass through unchanged.
	out, map_ := compose_hangul_runs([rune(hb_l_base)], [2])
	assert out == [rune(hb_l_base)]
	assert map_ == [2]
	out2, map2 := compose_hangul_runs([rune(hb_l_base), 0x41], [2, 9])
	assert out2 == [rune(hb_l_base), 0x41]
	assert map2 == [2, 9]
}

fn test_compose_hangul_runs_mixed() {
	out, map_ := compose_hangul_runs([0x41, rune(hb_l_base), rune(hb_v_base), 0x42], [
		0,
		1,
		2,
		3,
	])
	assert out == [0x41, rune(hb_s_base), 0x42]
	assert map_ == [0, 1, 3]
}

fn test_compose_hangul_runs_empty() {
	out, map_ := compose_hangul_runs([]rune{}, []int{})
	assert out.len == 0
	assert map_.len == 0
}

fn test_compose_hangul_runs_mapping_mismatch_passes_through() {
	// Without one origin per character there is nothing to rebase a cluster
	// onto, so the text is returned unfolded rather than mis-clustered.
	cps := [rune(hb_l_base), rune(hb_v_base)]
	out, map_ := compose_hangul_runs(cps, [0])
	assert out == cps
	assert map_ == [0]
}
