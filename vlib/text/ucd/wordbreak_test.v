module ucd

fn test_word_break_names_match_the_enum() {
	// The generated ordinals and the hand written enum must stay in step,
	// ordinal by ordinal.
	expected := ['Other', 'CR', 'LF', 'Newline', 'Extend', 'ZWJ', 'Regional_Indicator', 'Format',
		'Katakana', 'Hebrew_Letter', 'ALetter', 'Single_Quote', 'Double_Quote', 'MidNumLet', 'MidLetter',
		'MidNum', 'Numeric', 'ExtendNumLet', 'WSegSpace']
	names := parse_names(word_break_names_data)
	assert names.len == expected.len
	for i, name in expected {
		assert names[i] == name, 'word break ordinal ${i}'
	}
	assert WordBreakClass.other.str() == 'Other'
	assert WordBreakClass.aletter.str() == 'ALetter'
	assert WordBreakClass.wsegspace.str() == 'WSegSpace'
}

fn test_sentence_break_names_match_the_enum() {
	expected := ['Other', 'CR', 'LF', 'Extend', 'Sep', 'Format', 'Sp', 'Lower', 'Upper', 'OLetter',
		'Numeric', 'ATerm', 'SContinue', 'STerm', 'Close']
	names := parse_names(sentence_break_names_data)
	assert names.len == expected.len
	for i, name in expected {
		assert names[i] == name, 'sentence break ordinal ${i}'
	}
	assert SentenceBreakClass.other.str() == 'Other'
	assert SentenceBreakClass.aterm.str() == 'ATerm'
	assert SentenceBreakClass.sterm.str() == 'STerm'
}

fn test_word_break_of() {
	ranges := word_break_ranges()
	assert word_break_of(ranges, `a`) == .aletter
	assert word_break_of(ranges, `0`) == .numeric
	assert word_break_of(ranges, `\r`) == .cr
	assert word_break_of(ranges, `\n`) == .lf
	assert word_break_of(ranges, ` `) == .wsegspace
	assert word_break_of(ranges, rune(0x0301)) == .extend
	assert word_break_of(ranges, rune(0x200D)) == .zwj
	assert word_break_of(ranges, rune(0x1F1E6)) == .regional_indicator
	assert word_break_of(ranges, rune(0x05D0)) == .hebrew_letter
	assert word_break_of(ranges, rune(0x30A2)) == .katakana
	// Unassigned codepoints are Other, the UCD @missing value.
	assert word_break_of(ranges, rune(0x0378)) == .other
}

fn test_sentence_break_of() {
	ranges := sentence_break_ranges()
	assert sentence_break_of(ranges, `a`) == .lower
	assert sentence_break_of(ranges, `A`) == .upper
	assert sentence_break_of(ranges, `0`) == .numeric
	assert sentence_break_of(ranges, `.`) == .aterm
	assert sentence_break_of(ranges, `!`) == .sterm
	assert sentence_break_of(ranges, `,`) == .scontinue
	assert sentence_break_of(ranges, `)`) == .close
	assert sentence_break_of(ranges, ` `) == .sp
	assert sentence_break_of(ranges, `\n`) == .lf
	assert sentence_break_of(ranges, rune(0x0301)) == .extend
	assert sentence_break_of(ranges, rune(0x05D0)) == .oletter
	assert sentence_break_of(ranges, rune(0x0378)) == .other
}

fn test_emoji_tables() {
	// U+1F3FB EMOJI MODIFIER FITZPATRICK TYPE-1-2 is the skin tone itself,
	// and U+1F44D THUMBS UP SIGN is one of the bases it modifies.
	mods := emoji_mod_ranges()
	assert lookup_range(mods, 0x1F3FB, 0) == 1
	bases := emoji_base_ranges()
	assert lookup_range(bases, 0x1F44D, 0) == 1
	// U+00A9 COPYRIGHT SIGN is emoji but has a text default presentation,
	// which is exactly what the EBG table holds.
	ebg := ebg_ranges()
	assert lookup_range(ebg, 0x00A9, 0) == 1
	ep := word_ep_ranges()
	assert is_word_ep(ep, rune(0x1F600))
	assert !is_word_ep(ep, `a`)
}

fn test_incb_classes() {
	ranges := incb_ranges()
	// U+094D DEVANAGARI SIGN VIRAMA links, U+0915 DEVANAGARI LETTER KA is a
	// consonant that can close the link.
	assert is_incb_linker(ranges, rune(0x094D))
	assert is_incb_consonant(ranges, rune(0x0915))
	assert !is_incb_linker(ranges, `a`)
	assert !is_incb_consonant(ranges, `a`)
	assert !is_incb_extend(ranges, `a`)
	// Pick a real Extend entry out of the table rather than guessing one.
	extends := ranges.filter(it.value == 2)
	assert extends.len > 0
	assert is_incb_extend(ranges, rune(extends[0].lo))
}
