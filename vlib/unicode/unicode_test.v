module unicode

struct CategoryCase {
	r    rune
	cat  u8
	name string
}

fn test_category_every_general_category() {
	cases := [
		CategoryCase{ r: rune(0x41), cat: cat_lu, name: 'Lu' },
		CategoryCase{ r: rune(0x61), cat: cat_ll, name: 'Ll' },
		CategoryCase{ r: rune(0x1c5), cat: cat_lt, name: 'Lt' },
		CategoryCase{ r: rune(0x2b0), cat: cat_lm, name: 'Lm' },
		CategoryCase{ r: rune(0x5d0), cat: cat_lo, name: 'Lo' },
		CategoryCase{ r: rune(0x301), cat: cat_mn, name: 'Mn' },
		CategoryCase{ r: rune(0x903), cat: cat_mc, name: 'Mc' },
		CategoryCase{ r: rune(0x488), cat: cat_me, name: 'Me' },
		CategoryCase{ r: rune(0x660), cat: cat_nd, name: 'Nd' },
		CategoryCase{ r: rune(0x2160), cat: cat_nl, name: 'Nl' },
		CategoryCase{ r: rune(0xb2), cat: cat_no, name: 'No' },
		CategoryCase{ r: rune(0x5f), cat: cat_pc, name: 'Pc' },
		CategoryCase{ r: rune(0x2d), cat: cat_pd, name: 'Pd' },
		CategoryCase{ r: rune(0x28), cat: cat_ps, name: 'Ps' },
		CategoryCase{ r: rune(0x29), cat: cat_pe, name: 'Pe' },
		CategoryCase{ r: rune(0xab), cat: cat_pi, name: 'Pi' },
		CategoryCase{ r: rune(0xbb), cat: cat_pf, name: 'Pf' },
		CategoryCase{ r: rune(0x2e), cat: cat_po, name: 'Po' },
		CategoryCase{ r: rune(0x2b), cat: cat_sm, name: 'Sm' },
		CategoryCase{ r: rune(0x24), cat: cat_sc, name: 'Sc' },
		CategoryCase{ r: rune(0x5e), cat: cat_sk, name: 'Sk' },
		CategoryCase{ r: rune(0xa9), cat: cat_so, name: 'So' },
		CategoryCase{ r: rune(0x20), cat: cat_zs, name: 'Zs' },
		CategoryCase{ r: rune(0x2028), cat: cat_zl, name: 'Zl' },
		CategoryCase{ r: rune(0x2029), cat: cat_zp, name: 'Zp' },
		CategoryCase{ r: rune(0), cat: cat_cc, name: 'Cc' },
		CategoryCase{ r: rune(0xad), cat: cat_cf, name: 'Cf' },
		CategoryCase{ r: rune(0xd800), cat: cat_cs, name: 'Cs' },
		CategoryCase{ r: rune(0xe000), cat: cat_co, name: 'Co' },
		CategoryCase{ r: rune(0x378), cat: cat_cn, name: 'Cn' },
	]
	for c in cases {
		assert category(c.r) == c.cat
		assert category_name(c.r) == c.name
	}
}

fn test_category_range_edges() {
	// Each assertion sits on a table range edge or one code point outside it.
	assert category(rune(0x1f)) == cat_cc
	assert category(rune(0x20)) == cat_zs
	assert category(rune(0x30)) == cat_nd
	assert category(rune(0x39)) == cat_nd
	assert category(rune(0x3a)) == cat_po
	assert category(rune(0x40)) == cat_po
	assert category(rune(0x41)) == cat_lu
	assert category(rune(0x5a)) == cat_lu
	assert category(rune(0x5b)) == cat_ps
	assert category(rune(0x60)) == cat_sk
	assert category(rune(0x61)) == cat_ll
	assert category(rune(0x7a)) == cat_ll
	assert category(rune(0x7b)) == cat_ps
	assert category(rune(0x7e)) == cat_sm
	assert category(rune(0x7f)) == cat_cc
	assert category(rune(0x9f)) == cat_cc
	assert category(rune(0xa0)) == cat_zs
	assert category(rune(0xd6)) == cat_lu
	assert category(rune(0xd7)) == cat_sm
	assert category(rune(0xd8)) == cat_lu
	assert category(rune(0xde)) == cat_lu
	assert category(rune(0xdf)) == cat_ll
	assert category(rune(0xf6)) == cat_ll
	assert category(rune(0xf7)) == cat_sm
	assert category(rune(0xf8)) == cat_ll
	assert category(rune(0xff)) == cat_ll
	assert category(rune(0x100)) == cat_lu
	assert category(rune(0x101)) == cat_ll
}

fn test_codepoint_boundaries() {
	// Lowest and highest valid code points, plus the plane edges.
	assert category(rune(0)) == cat_cc
	assert category(rune(0x10fffd)) == cat_co
	assert category(rune(0x10ffff)) == cat_cn
	// Surrogates and private use blocks.
	assert category(rune(0xd7ff)) == cat_cn
	assert category(rune(0xd800)) == cat_cs
	assert category(rune(0xdfff)) == cat_cs
	assert category(rune(0xe000)) == cat_co
	assert category(rune(0xf8ff)) == cat_co
	// Noncharacters stay unassigned; the replacement character is a symbol.
	assert category(rune(0xfdd0)) == cat_cn
	assert category(rune(0xfffd)) == cat_so
	assert category(rune(0xfffe)) == cat_cn
	assert category(rune(0xffff)) == cat_cn
}

fn test_invalid_runes() {
	// Code points past the Unicode range report Cn and no properties.
	for r in [rune(0x110000), rune(0x7fffffff)] {
		assert category(r) == cat_cn
		assert category_name(r) == 'Cn'
		assert !is_letter(r)
		assert !is_digit(r)
		assert !is_number(r)
		assert !is_space(r)
		assert !is_punct(r)
		assert !is_symbol(r)
		assert !is_mark(r)
		assert !is_control(r)
		assert !is_alphabetic(r)
		assert !is_upper(r)
		assert !is_lower(r)
		assert to_lower(r) == r
		assert to_upper(r) == r
		assert to_title(r) == r
		assert fold(r) == r
	}
}

fn test_category_predicates_every_subcategory() {
	// Every P* category is punctuation.
	for r in [rune(0x5f), rune(0x2d), rune(0x28), rune(0x29), rune(0xab), rune(0xbb), rune(0x2e)] {
		assert is_punct(r)
	}
	// Every S* category is a symbol.
	for r in [rune(0x2b), rune(0x24), rune(0x5e), rune(0xa9)] {
		assert is_symbol(r)
	}
	// Every M* category is a mark.
	for r in [rune(0x301), rune(0x903), rune(0x488)] {
		assert is_mark(r)
	}
	// The groups do not overlap.
	assert !is_punct(rune(0x24))
	assert !is_punct(rune(0x2b))
	assert !is_symbol(rune(0x2e))
	assert !is_mark(rune(0x41))
	assert !is_letter(rune(0x301))
}

fn test_control() {
	assert is_control(rune(0))
	assert is_control(rune(0x1f))
	assert is_control(rune(0x7f))
	assert is_control(rune(0x85))
	assert is_control(rune(0x9f))
	// U+0085 is both a control and white space.
	assert is_space(rune(0x85))
	// Format characters and surrogates are not controls.
	assert !is_control(rune(0xad))
	assert !is_control(rune(0xd800))
	assert !is_control(rune(0x20))
}

fn test_numeric_properties() {
	// Nd is a digit and a number.
	assert is_digit(rune(0x30)) && is_number(rune(0x30))
	assert is_digit(rune(0x660)) && is_number(rune(0x660))
	assert is_digit(rune(0x6f0)) && is_number(rune(0x6f0))
	assert is_digit(rune(0x1d7ce)) && is_number(rune(0x1d7ce))
	// Nl and No are numbers but not digits.
	assert !is_digit(rune(0x2160)) && is_number(rune(0x2160))
	assert !is_digit(rune(0x3007)) && is_number(rune(0x3007))
	assert !is_digit(rune(0xb2)) && is_number(rune(0xb2))
	assert !is_digit(rune(0xbd)) && is_number(rune(0xbd))
	// Letters and marks are not numbers.
	assert !is_number(rune(0x41))
	assert !is_number(rune(0x301))
}

fn test_digit_span_edges() {
	assert !is_digit(rune(0x2f))
	assert is_digit(rune(0x30))
	assert is_digit(rune(0x39))
	assert !is_digit(rune(0x3a))
}

fn test_space_span_edges() {
	// Every White_Space span, at both edges and one code point outside.
	assert !is_space(rune(0x8))
	assert is_space(rune(0x9))
	assert is_space(rune(0xd))
	assert !is_space(rune(0xe))
	assert !is_space(rune(0x1f))
	assert is_space(rune(0x20))
	assert !is_space(rune(0x21))
	assert !is_space(rune(0x84))
	assert is_space(rune(0x85))
	assert !is_space(rune(0x86))
	assert !is_space(rune(0x9f))
	assert is_space(rune(0xa0))
	assert !is_space(rune(0xa1))
	assert !is_space(rune(0x167f))
	assert is_space(rune(0x1680))
	assert !is_space(rune(0x1681))
	assert !is_space(rune(0x1fff))
	assert is_space(rune(0x2000))
	assert is_space(rune(0x200a))
	assert !is_space(rune(0x200b))
	assert !is_space(rune(0x2027))
	assert is_space(rune(0x2028))
	assert is_space(rune(0x2029))
	assert !is_space(rune(0x202a))
	assert !is_space(rune(0x202e))
	assert is_space(rune(0x202f))
	assert !is_space(rune(0x2030))
	assert !is_space(rune(0x205e))
	assert is_space(rune(0x205f))
	assert !is_space(rune(0x2060))
	assert !is_space(rune(0x2fff))
	assert is_space(rune(0x3000))
	assert !is_space(rune(0x3001))
}

fn test_alphabetic_span_edges() {
	assert !is_alphabetic(rune(0x40))
	assert is_alphabetic(rune(0x41))
	assert is_alphabetic(rune(0x5a))
	assert !is_alphabetic(rune(0x5b))
	assert !is_alphabetic(rune(0x60))
	assert is_alphabetic(rune(0x61))
	assert is_alphabetic(rune(0x7a))
	assert !is_alphabetic(rune(0x7b))
	// Alphabetic includes Nl and marks with Other_Alphabetic.
	assert is_alphabetic(rune(0x2160))
	assert is_alphabetic(rune(0x3007))
	assert is_alphabetic(rune(0x5b0))
	assert is_alphabetic(rune(0x903))
	// Not every mark or digit is alphabetic.
	assert !is_alphabetic(rune(0x301))
	assert !is_alphabetic(rune(0x660))
	assert !is_alphabetic(rune(0x110000))
}

fn test_upper_lower_properties() {
	// ASCII span edges.
	assert !is_upper(rune(0x40))
	assert is_upper(rune(0x41))
	assert is_upper(rune(0x5a))
	assert !is_upper(rune(0x5b))
	assert !is_lower(rune(0x60))
	assert is_lower(rune(0x61))
	assert is_lower(rune(0x7a))
	assert !is_lower(rune(0x7b))
	// Other_Uppercase / Other_Lowercase beyond the letter categories.
	assert is_upper(rune(0x2160))
	assert is_lower(rune(0x2170))
	assert is_lower(rune(0xaa))
	// Titlecase letters are neither upper nor lower.
	assert !is_upper(rune(0x1c5))
	assert !is_lower(rune(0x1c5))
	assert !is_upper(rune(0x660))
	assert !is_lower(rune(0x660))
	assert !is_upper(rune(0x110000))
	assert !is_lower(rune(0x110000))
}

fn test_case_mapping_identity() {
	// Code points without a case mapping stay unchanged.
	for r in [rune(0x35), rune(0x660), rune(0x301)] {
		assert to_lower(r) == r
		assert to_upper(r) == r
		assert to_title(r) == r
		assert fold(r) == r
	}
}

fn test_case_mapping_planes() {
	// Cherokee: the uppercase block maps down to the small-letter block.
	assert to_lower(rune(0x13a0)) == rune(0xab70)
	assert to_upper(rune(0xab70)) == rune(0x13a0)
	// Deseret, supplementary plane.
	assert to_lower(rune(0x10400)) == rune(0x10428)
	assert to_upper(rune(0x10428)) == rune(0x10400)
	// Sharp s has no simple uppercase; only full folding expands it.
	assert to_upper(rune(0xdf)) == rune(0xdf)
	assert to_lower(rune(0x1e9e)) == rune(0xdf)
}

fn test_title_mapping() {
	assert to_title(`a`) == `A`
	assert to_title(rune(0x1c4)) == rune(0x1c5)
	assert to_title(rune(0x1c5)) == rune(0x1c5)
	assert to_title(rune(0x1c6)) == rune(0x1c5)
}

fn test_folding_greek() {
	// Final sigma folds to sigma; both uppercase to capital sigma.
	assert fold(rune(0x3c2)) == rune(0x3c3)
	assert fold(rune(0x3a3)) == rune(0x3c3)
	assert to_upper(rune(0x3c2)) == rune(0x3a3)
}

fn test_fold_full_expansions() {
	assert fold_full(rune(0xfb00)) == 'ff'
	assert fold_full(rune(0x1e9e)) == 'ss'
	assert fold_full(rune(0x149)) == rune(0x2bc).str() + 'n'
	assert fold_full(rune(0x130)) == 'i' + rune(0x307).str()
	// No full mapping: falls back to the simple fold, also for
	// supplementary-plane code points.
	assert fold_full(rune(0x10400)) == rune(0x10428).str()
}
