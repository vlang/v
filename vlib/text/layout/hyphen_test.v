module layout

// Hyphenation pins: the generated US-English table through the documented
// example, then hand-constructed Liang patterns whose votes can be traced on
// paper, so the algorithm is tested apart from the table.

fn test_hyphen_patterns_are_clean_rows() {
	pats := hyphen_patterns()
	assert pats.len > 0
	for p in pats {
		assert p.len > 0
		assert !p.starts_with('#')
		assert p.trim_space() == p
	}
}

fn test_hyphenate_us_english_example() {
	// The doc comment's own example: hy-phen-ation.
	assert hyphenate('hyphenation'.runes(), hyphen_patterns()) == [2, 6]
	// Matching folds case, so the capitalised spelling agrees.
	assert hyphenate('Hyphenation'.runes(), hyphen_patterns()) == [2, 6]
}

fn test_hyphenate_short_words_have_no_points() {
	assert hyphenate(''.runes(), hyphen_patterns()) == []
	assert hyphenate('a'.runes(), hyphen_patterns()) == []
	// Shorter than the two edge minima combined.
	assert hyphenate('the'.runes(), hyphen_patterns()) == []
	assert hyphenate('abcd'.runes(), hyphen_patterns()) == []
}

fn test_hyphenate_custom_pattern_votes() {
	// "c1d" votes level 1 at the gap before d, which "abcdef" may use
	// (3 characters left, 3 right) and "abcde" may not (only 2 on the right).
	assert hyphenate('abcdef'.runes(), ['c1d']) == [3]
	assert hyphenate('abcde'.runes(), ['c1d']) == []
	// Pattern letters fold to lower case.
	assert hyphenate('ABCDEF'.runes(), ['C1D']) == [3]
}

fn test_hyphenate_edge_minima() {
	// A vote at the first gap is hidden by the left minimum.
	assert hyphenate('abcdef'.runes(), ['a1b']) == []
	// A vote too close to the end is hidden by the right minimum.
	assert hyphenate('abcdef'.runes(), ['d1e']) == []
	// The same vote at a legal gap survives.
	assert hyphenate('abcdef'.runes(), ['b1c']) == [2]
}

fn test_hyphenate_even_level_suppresses_odd() {
	// Overlaid levels take the maximum: an even 2 wins over an odd 1 and
	// the gap does not break.
	assert hyphenate('abcdef'.runes(), ['c1d', 'c2d']) == []
	assert hyphenate('abcdef'.runes(), ['c2d', 'c1d']) == []
}

fn test_hyphenate_word_edge_pattern() {
	// The leading '.' is the word edge, so this matches only at the start.
	assert hyphenate('abcdef'.runes(), ['.ab1c']) == [2]
}

fn test_hyphenate_skips_unusable_patterns() {
	// A row with no letters is skipped.
	assert hyphenate('abcdef'.runes(), ['123']) == []
	// A row longer than the padded word cannot match.
	assert hyphenate('abcdef'.runes(), ['abcdefg1h']) == []
	// A row with letters but no matching position changes nothing.
	assert hyphenate('abcdef'.runes(), ['x1y']) == []
}

fn test_hyphenate_returns_increasing_indices() {
	word := 'hyphenation'.runes()
	pts := hyphenate(word, hyphen_patterns())
	mut prev := 0
	for p in pts {
		assert p > prev
		assert p >= hyphen_left_min
		assert word.len - p >= hyphen_right_min
		prev = p
	}
}
