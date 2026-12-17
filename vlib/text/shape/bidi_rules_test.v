module shape

import text.ucd

// bidi_rules_test pins the UAX#9 rule functions one rule at a time, on
// hand-built type arrays, so a failure names the rule rather than a paragraph
// that resolved the wrong way.

fn br_identity(n int) []int {
	mut ids := []int{len: n}
	for i in 0 .. n {
		ids[i] = i
	}
	return ids
}

fn test_is_removed() {
	assert is_removed(.x9_removed)
	assert !is_removed(.l)
	assert !is_removed(.on)
}

fn test_strong_at() {
	types := [ucd.BidiClass.l, .en, .r, .al, .on]
	assert strong_at(types, 0) == .l
	// Numbers are not strong for the last-strong scans of W2 and W7.
	assert strong_at(types, 1) == .class_none
	assert strong_at(types, 2) == .r
	assert strong_at(types, 3) == .al
	assert strong_at(types, 4) == .class_none
}

fn test_is_isolate_or_pdi() {
	assert is_isolate_or_pdi(.lri)
	assert is_isolate_or_pdi(.rli)
	assert is_isolate_or_pdi(.fsi)
	assert is_isolate_or_pdi(.pdi)
	assert !is_isolate_or_pdi(.l)
}

fn test_strong_as_r() {
	assert strong_as_r(.l) == .l
	assert strong_as_r(.r) == .r
	// Numbers count as R for N0.
	assert strong_as_r(.en) == .r
	assert strong_as_r(.an) == .r
	assert strong_as_r(.on) == .class_none
}

fn test_w1_nsm_takes_previous_type() {
	mut types := [ucd.BidiClass.l, .nsm, .nsm]
	orig := types.clone()
	apply_w_rules(mut types, orig, br_identity(3), .l)
	assert types == [ucd.BidiClass.l, .l, .l]
}

fn test_w1_nsm_after_isolate_becomes_on() {
	mut types := [ucd.BidiClass.lri, .nsm]
	orig := types.clone()
	apply_w_rules(mut types, orig, br_identity(2), .l)
	assert types == [ucd.BidiClass.lri, .on]
}

fn test_w2_en_after_al_becomes_an() {
	// W2 runs before W3, so the AL is still AL when the EN is rewritten.
	mut types := [ucd.BidiClass.al, .en]
	orig := types.clone()
	apply_w_rules(mut types, orig, br_identity(2), .l)
	assert types == [ucd.BidiClass.r, .an]
}

fn test_w3_al_becomes_r() {
	mut types := [ucd.BidiClass.al]
	orig := types.clone()
	apply_w_rules(mut types, orig, br_identity(1), .r)
	assert types == [ucd.BidiClass.r]
}

fn test_w4_es_between_ens() {
	// sos r keeps W7 from turning the ENs into L, so W4's answer stays visible.
	mut types := [ucd.BidiClass.en, .es, .en]
	orig := types.clone()
	apply_w_rules(mut types, orig, br_identity(3), .r)
	assert types == [ucd.BidiClass.en, .en, .en]
}

fn test_w4_cs_between_ans() {
	mut types := [ucd.BidiClass.an, .cs, .an]
	orig := types.clone()
	apply_w_rules(mut types, orig, br_identity(3), .r)
	assert types == [ucd.BidiClass.an, .an, .an]
}

fn test_w5_et_run_adjacent_to_en() {
	mut types := [ucd.BidiClass.en, .et, .et]
	orig := types.clone()
	apply_w_rules(mut types, orig, br_identity(3), .r)
	assert types == [ucd.BidiClass.en, .en, .en]
}

fn test_w6_leftover_et_becomes_on() {
	mut types := [ucd.BidiClass.et]
	orig := types.clone()
	apply_w_rules(mut types, orig, br_identity(1), .r)
	assert types == [ucd.BidiClass.on]
}

fn test_w7_en_after_l_becomes_l() {
	mut types := [ucd.BidiClass.l, .en]
	orig := types.clone()
	apply_w_rules(mut types, orig, br_identity(2), .l)
	assert types == [ucd.BidiClass.l, .l]
	// After R the EN keeps its type: it is not a European number in an LTR
	// context.
	mut types2 := [ucd.BidiClass.r, .en]
	orig2 := types2.clone()
	apply_w_rules(mut types2, orig2, br_identity(2), .r)
	assert types2 == [ucd.BidiClass.r, .en]
}

fn test_w_rules_skip_removed() {
	mut types := [ucd.BidiClass.x9_removed, .nsm]
	orig := [ucd.BidiClass.bn, .nsm]
	apply_w_rules(mut types, orig, br_identity(2), .r)
	// The removed character is not the NSM's predecessor; sos is.
	assert types == [ucd.BidiClass.x9_removed, .r]
}

fn test_preceding_strong() {
	assert preceding_strong([ucd.BidiClass.l, .on, .on], 3, .r) == .l
	assert preceding_strong([ucd.BidiClass.on], 1, .r) == .r
}

fn test_propagate_marks() {
	mut types := [ucd.BidiClass.on, .nsm, .nsm, .l]
	orig := [ucd.BidiClass.on, .nsm, .nsm, .l]
	propagate_marks(mut types, orig, br_identity(4), 0, .r)
	// The bracket itself keeps its new type from N0; only the marks change.
	assert types == [ucd.BidiClass.on, .r, .r, .l]
}

fn test_n1_neutral_between_same_strong() {
	mut types := [ucd.BidiClass.l, .on, .l]
	apply_n_rules(mut types, .l, .l, [u8(0), 0, 0], br_identity(3))
	assert types == [ucd.BidiClass.l, .l, .l]

	mut types2 := [ucd.BidiClass.r, .on, .r]
	apply_n_rules(mut types2, .r, .r, [u8(1), 1, 1], br_identity(3))
	assert types2 == [ucd.BidiClass.r, .r, .r]
}

fn test_n2_neutral_between_opposites_takes_embedding() {
	mut types := [ucd.BidiClass.l, .on, .r]
	apply_n_rules(mut types, .l, .r, [u8(0), 0, 0], br_identity(3))
	assert types == [ucd.BidiClass.l, .l, .r]

	mut types2 := [ucd.BidiClass.r, .on, .l]
	apply_n_rules(mut types2, .r, .l, [u8(1), 1, 1], br_identity(3))
	assert types2 == [ucd.BidiClass.r, .r, .l]
}

fn test_n_rules_isolate_is_neutral() {
	mut types := [ucd.BidiClass.l, .lri, .l]
	apply_n_rules(mut types, .l, .l, [u8(0), 0, 0], br_identity(3))
	assert types == [ucd.BidiClass.l, .l, .l]
}

fn test_n_rules_removed_breaks_neutral_run() {
	mut types := [ucd.BidiClass.l, .x9_removed, .on, .r]
	apply_n_rules(mut types, .l, .r, [u8(0), 0, 1, 0], br_identity(4))
	// The neutral before the removed character sees no strong left neighbour,
	// so it takes the embedding direction of its own level.
	assert types[2] == .r
}

fn test_i1_even_level() {
	mut levels := [u8(0), 0, 0]
	apply_i_rules([ucd.BidiClass.r, .en, .an], [u8(0), 0, 0], mut levels, br_identity(3))
	assert levels == [u8(1), 2, 2]
	// L at an even level stays.
	mut levels2 := [u8(0)]
	apply_i_rules([ucd.BidiClass.l], [u8(0)], mut levels2, br_identity(1))
	assert levels2 == [u8(0)]
}

fn test_i2_odd_level() {
	mut levels := [u8(1), 1, 1]
	apply_i_rules([ucd.BidiClass.l, .en, .an], [u8(1), 1, 1], mut levels, br_identity(3))
	assert levels == [u8(2), 2, 2]
	// R at an odd level stays.
	mut levels2 := [u8(1)]
	apply_i_rules([ucd.BidiClass.r], [u8(1)], mut levels2, br_identity(1))
	assert levels2 == [u8(1)]
}

fn test_l1_separator_and_whitespace_before_it() {
	mut levels := [u8(1), 1, 1]
	apply_l1([ucd.BidiClass.l, .ws, .s], mut levels, 0)
	assert levels == [u8(1), 0, 0]
}

fn test_l1_trailing_whitespace() {
	mut levels := [u8(1), 1]
	apply_l1([ucd.BidiClass.l, .ws], mut levels, 0)
	assert levels == [u8(1), 0]
	// Isolate formatting characters count as whitespace for L1.
	mut levels2 := [u8(1), 1]
	apply_l1([ucd.BidiClass.lri, .s], mut levels2, 0)
	assert levels2 == [u8(0), 0]
}

fn test_reorder_by_levels_basic() {
	order := reorder_by_levels([u8(0), 1, 1, 0], [true, true, true, true])
	assert order == [0, 2, 1, 3]
}

fn test_reorder_by_levels_two_levels() {
	// Level 2 reverses the two characters of the first RTL span, then level 1
	// reverses each maximal run at or above it: the pair at 1..3 and the
	// trailing pair at 4..6, which is why the two runs swap internally but do
	// not move relative to each other.
	order := reorder_by_levels([u8(0), 2, 2, 0, 1, 1], [true, true, true, true, true, true])
	assert order == [0, 1, 2, 3, 5, 4]
}

fn test_reorder_by_levels_skips_invisible() {
	// The two invisible characters sit between level-1 characters; skipping
	// them changes what the reversal sees.
	order := reorder_by_levels([u8(1), 2, 2, 1], [true, false, false, true])
	assert order == [3, 0]
}

fn test_reorder_by_levels_empty() {
	assert reorder_by_levels([]u8{}, []bool{}).len == 0
}

fn test_reverse_slice() {
	mut order := [1, 2, 3, 4, 5]
	reverse_slice(mut order, 1, 4)
	assert order == [1, 4, 3, 2, 5]
}

fn test_find_bracket_pairs_simple() {
	cps := [rune(0x28), rune(0x61), rune(0x29)]
	types := [ucd.BidiClass.on, .l, .on]
	pairs := find_bracket_pairs(bracket_table(), cps, types, br_identity(3))
	assert pairs.len == 1
	assert pairs[0].open == 0
	assert pairs[0].close == 2
}

fn test_find_bracket_pairs_nested() {
	// ( [ a ] ) pairs the inner bracket first and the outer one around it,
	// then reports them in opening order.
	cps := [rune(0x28), rune(0x5B), rune(0x61), rune(0x5D), rune(0x29)]
	types := [ucd.BidiClass.on, .on, .l, .on, .on]
	pairs := find_bracket_pairs(bracket_table(), cps, types, br_identity(5))
	assert pairs.len == 2
	assert pairs[0].open == 0 && pairs[0].close == 4
	assert pairs[1].open == 1 && pairs[1].close == 3
}

fn test_find_bracket_pairs_unmatched_closer() {
	cps := [rune(0x29)]
	types := [ucd.BidiClass.on]
	assert find_bracket_pairs(bracket_table(), cps, types, br_identity(1)).len == 0
}

fn test_find_bracket_pairs_only_on_types() {
	// BD14/BD15: a bracket whose current type is not ON is not a bracket.
	cps := [rune(0x28), rune(0x29)]
	types := [ucd.BidiClass.l, .on]
	assert find_bracket_pairs(bracket_table(), cps, types, br_identity(2)).len == 0
}

fn test_find_bracket_pairs_canonical() {
	// U+2329 pairs with U+3009 through their canonical equivalents.
	cps := [rune(0x2329), rune(0x3009)]
	types := [ucd.BidiClass.on, .on]
	pairs := find_bracket_pairs(bracket_table(), cps, types, br_identity(2))
	assert pairs.len == 1
	assert pairs[0].open == 0 && pairs[0].close == 1
}

fn test_find_bracket_pairs_63_deep_limit() {
	mut cps := []rune{len: 63, init: rune(0x28)}
	cps << rune(0x29)
	mut types := []ucd.BidiClass{len: 64, init: .on}
	pairs := find_bracket_pairs(bracket_table(), cps, types, br_identity(64))
	assert pairs.len == 1
	assert pairs[0].open == 62 && pairs[0].close == 63
	// A 64th opener overflows the stack and BD16 reports no pair at all.
	mut deep := []rune{len: 64, init: rune(0x28)}
	deep << rune(0x29)
	mut deep_types := []ucd.BidiClass{len: 65, init: .on}
	assert find_bracket_pairs(bracket_table(), deep, deep_types, br_identity(65)).len == 0
}

fn test_apply_n0_matching_inside() {
	mut types := [ucd.BidiClass.on, .l, .on]
	orig := types.clone()
	cps := [rune(0x28), rune(0x61), rune(0x29)]
	apply_n0(mut types, cps, orig, br_identity(3), [u8(0), 0, 0], .l, bracket_table())
	assert types == [ucd.BidiClass.l, .l, .l]
}

fn test_apply_n0_opposite_inside_follows_before() {
	// At an LTR embedding the bracket encloses an R, and the strong type
	// before it is R too, so the pair takes R.
	mut types := [ucd.BidiClass.on, .r, .on]
	orig := types.clone()
	cps := [rune(0x28), rune(0x5D0), rune(0x29)]
	apply_n0(mut types, cps, orig, br_identity(3), [u8(0), 0, 0], .r, bracket_table())
	assert types == [ucd.BidiClass.r, .r, .r]
}

fn test_apply_n0_no_strong_inside_leaves_brackets() {
	mut types := [ucd.BidiClass.on, .on, .on]
	orig := types.clone()
	cps := [rune(0x28), rune(0x20), rune(0x29)]
	apply_n0(mut types, cps, orig, br_identity(3), [u8(0), 0, 0], .l, bracket_table())
	assert types == [ucd.BidiClass.on, .on, .on]
}

fn test_boundary_type() {
	types := [ucd.BidiClass.l, .l]
	levels := [u8(0), 1]
	// sos before index 0 uses the paragraph level.
	assert boundary_type(types, levels, 0, 0, true) == .l
	// sos at index 1 takes the max of its level and the previous one.
	assert boundary_type(types, levels, 0, 1, true) == .r
	// eos after index 0 looks ahead to index 1.
	assert boundary_type(types, levels, 0, 0, false) == .r
}

fn test_boundary_type_skips_removed() {
	types := [ucd.BidiClass.l, .x9_removed, .l]
	levels := [u8(0), 5, 1]
	assert boundary_type(types, levels, 0, 2, true) == .r
}

fn test_imax_u8() {
	assert imax_u8(3, 5) == 5
	assert imax_u8(7, 2) == 7
}

fn test_level_direction() {
	assert level_direction(0) == .l
	assert level_direction(1) == .r
	assert level_direction(2) == .l
}
