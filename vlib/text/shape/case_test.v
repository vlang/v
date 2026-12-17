module shape

fn test_ascii_lower() {
	assert ascii_lower('AbC') == 'abc'
	assert ascii_lower('tr-TR') == 'tr-tr'
	assert ascii_lower('') == ''
}

fn test_norm_locale() {
	// The primary subtag only, lowercased, with - and _ equivalent.
	assert norm_locale('TR_tr') == 'tr'
	assert norm_locale('en-US') == 'en'
	assert norm_locale(' AZ ') == 'az'
	assert norm_locale('') == ''
}

fn test_to_upper_ascii() {
	assert to_upper([rune(0x61), rune(0x62), rune(0x63)], '') == [rune(0x41), rune(0x42), rune(0x43)]
	// Characters without a row map to themselves.
	assert to_upper([rune(0x31), rune(0x20)], '') == [rune(0x31), rune(0x20)]
}

fn test_to_lower_ascii() {
	assert to_lower([rune(0x41), rune(0x42)], '') == [rune(0x61), rune(0x62)]
}

fn test_to_upper_expands_sharp_s() {
	// U+00DF has the 1-to-N uppercase SS.
	assert to_upper([rune(0xDF)], '') == [rune(0x53), rune(0x53)]
}

fn test_turkish_dotted_i() {
	// In tr and az, i uppercases to I-with-dot and I lowercases to dotless i.
	assert to_upper([rune(0x69)], 'tr') == [rune(0x130)]
	assert to_upper([rune(0x69)], 'az') == [rune(0x130)]
	assert to_upper([rune(0x69)], 'en') == [rune(0x49)]
	assert to_lower([rune(0x49)], 'tr') == [rune(0x131)]
	assert to_lower([rune(0x49)], 'en') == [rune(0x69)]
	// I-with-dot lowercases to i plus dot everywhere, and to i alone in tr.
	assert to_lower([rune(0x130)], '') == [rune(0x69), rune(0x307)]
	assert to_lower([rune(0x130)], 'tr') == [rune(0x69)]
}

fn test_turkish_i_before_dot() {
	// An I followed by a dot is not the dotless case: it lowercases to i and
	// the dot that follows it is deleted.
	assert to_lower([rune(0x49), rune(0x307)], 'tr') == [rune(0x69)]
	assert to_lower([rune(0x49), rune(0x307)], '') == [rune(0x69), rune(0x307)]
}

fn test_final_sigma() {
	// A sigma at the end of a word lowercases to the final form, and the
	// combining mark after it is skipped when deciding that.
	assert to_lower([rune(0x391), rune(0x3A3)], '') == [rune(0x3B1), rune(0x3C2)]
	assert to_lower([rune(0x391), rune(0x3A3), rune(0x2E)], '') == [rune(0x3B1), rune(0x3C2),
		rune(0x2E)]
	assert to_lower([rune(0x391), rune(0x3A3), rune(0x301)], '') == [rune(0x3B1), rune(0x3C2),
		rune(0x301)]
	// Elsewhere it is the ordinary small sigma, including a lone sigma with
	// no cased letter before it.
	assert to_lower([rune(0x391), rune(0x3A3), rune(0x391)], '') == [rune(0x3B1), rune(0x3C3),
		rune(0x3B1)]
	assert to_lower([rune(0x3A3)], '') == [rune(0x3C3)]
}

fn test_to_title_words() {
	assert to_title('hello world'.runes(), '') == 'Hello World'.runes()
	assert to_title('a b'.runes(), '') == 'A B'.runes()
}

fn test_to_title_uses_title_table_for_digraph() {
	// U+01F3 titles to U+01F2, which upper alone would give as U+01F1.
	assert to_title([rune(0x01F3)], '') == [rune(0x01F2)]
	assert to_upper([rune(0x01F3)], '') == [rune(0x01F1)]
}

fn test_to_title_mark_does_not_break_word() {
	// A combining mark rides on the letter before it, so the b after it is
	// still inside the word and lowercases.
	assert to_title([rune(0x61), rune(0x301), rune(0x62)], '') == [rune(0x41), rune(0x301), rune(0x62)]
}

fn test_parse_case_map() {
	m := parse_case_map('0041 0061\n\n0062\n0063 0064 0065\n')
	assert m.len == 2
	assert m[u32(0x41)] == [rune(0x61)]
	assert m[u32(0x63)] == [rune(0x64), rune(0x65)]
}

fn test_parse_hex_runes() {
	assert parse_hex_runes('0130 0307') == [rune(0x130), rune(0x307)]
	assert parse_hex_runes('') == []rune{}
}

fn test_parse_cond_cases() {
	cases := parse_cond_cases('0049; 0131; 0049; 0049; tr Not_Before_Dot\n0049; 0069\n')
	assert cases.len == 1
	assert cases[0].cp == u32(0x49)
	assert cases[0].lower == [rune(0x131)]
	assert cases[0].title == [rune(0x49)]
	assert cases[0].upper == [rune(0x49)]
	assert cases[0].conditions == 'tr Not_Before_Dot'
}

fn test_case_tables_and_predicates() {
	upper, lower, title, conds, comb := case_tables()
	assert upper.len > 0
	assert lower.len > 0
	assert title.len > 0
	assert conds.len > 0
	assert comb.len > 0
	assert is_cased_cp(u32(0x41), upper, lower, title)
	assert is_cased_cp(u32(0xDF), upper, lower, title)
	assert !is_cased_cp(u32(0x31), upper, lower, title)
	assert is_mark_cp(u32(0x301), comb)
	assert !is_mark_cp(u32(0x41), comb)
}

fn test_cond_matches_locale() {
	upper, lower, title, _, comb := case_tables()
	cps := [rune(0x49)]
	assert cond_matches('tr', cps, 0, 'tr', upper, lower, title, comb)
	assert cond_matches('tr', cps, 0, 'TR-tr', upper, lower, title, comb)
	assert !cond_matches('tr', cps, 0, 'en', upper, lower, title, comb)
	assert cond_matches('Not_tr', cps, 0, 'en', upper, lower, title, comb)
	// An empty condition list holds.
	assert cond_matches('', cps, 0, '', upper, lower, title, comb)
}

fn test_find_cond_returns_turkish_row() {
	upper, lower, title, conds, comb := case_tables()
	cps := [rune(0x49)]
	c := find_cond(conds, u32(0x49), cps, 0, 'tr', upper, lower, title, comb) or {
		assert false, 'no Turkish row for I'
		return
	}
	assert c.lower == [rune(0x131)]
	// With a dot after the I the Not_Before_Dot condition fails and the
	// unconditional mapping applies.
	dot_cps := [rune(0x49), rune(0x307)]
	mut found := false
	if c2 := find_cond(conds, u32(0x49), dot_cps, 0, 'tr', upper, lower, title, comb) {
		found = c2.cp == u32(0x49)
	}
	assert !found
}
