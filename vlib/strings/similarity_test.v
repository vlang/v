import strings

fn test_levenshtein_distance_percentage_empty_strings() {
	assert strings.levenshtein_distance_percentage('', '') == 100.0
	assert strings.levenshtein_distance_percentage('same', 'same') == 100.0
	assert strings.levenshtein_distance_percentage('', 'a') == 0.0
	assert strings.levenshtein_distance_percentage('a', '') == 0.0
	assert strings.levenshtein_distance_percentage('cats', 'hats') == 75.0
}

fn test_levenshtein_distance() {
	assert strings.levenshtein_distance('', '') == 0
	assert strings.levenshtein_distance('one', 'one') == 0
	assert strings.levenshtein_distance('', 'two') == 3
	assert strings.levenshtein_distance('three', '') == 5
	assert strings.levenshtein_distance('bananna', '') == 7
	assert strings.levenshtein_distance('cats', 'hats') == 1
	assert strings.levenshtein_distance('hugs', 'shrugs') == 2
	assert strings.levenshtein_distance('broom', 'shroom') == 2
	assert strings.levenshtein_distance('flomax', 'volmax') == 3
	assert strings.levenshtein_distance('ab', 'cd') == 2
}

fn test_hamming_distance() {
	assert strings.hamming_distance('', '') == 0
	assert strings.hamming_distance('one', 'one') == 0
	assert strings.hamming_distance('', 'two') == 3
	assert strings.hamming_distance('three', '') == 5
	assert strings.hamming_distance('bananna', '') == 7
	assert strings.hamming_distance('cats', 'hats') == 1
	assert strings.hamming_distance('hugs', 'shrugs') == 6
	assert strings.hamming_distance('broom', 'shroom') == 5
	assert strings.hamming_distance('flomax', 'volmax') == 3
	assert strings.hamming_distance('ab', 'cd') == 2
}

fn test_hamming_similarity() {
	assert strings.hamming_similarity('', '') == 1.0
	assert strings.hamming_similarity('one', 'one') == 1.0
	assert strings.hamming_similarity('', 'two') == 0
	assert strings.hamming_similarity('three', '') == 0
	assert strings.hamming_similarity('bananna', '') == 0
	assert strings.hamming_similarity('cats', 'hats') == 0.75
	assert strings.hamming_similarity('hugs', 'shrugs') == 0
	assert strings.hamming_similarity('broom', 'shroom') == 0.1666666865348816
	assert strings.hamming_similarity('flomax', 'volmax') == 0.5
	assert strings.hamming_similarity('ab', 'cd') == 0
}

fn test_jaro_similarity() {
	assert strings.jaro_similarity('', '') == 1
	assert strings.jaro_similarity('one', 'one') == 1
	assert strings.jaro_similarity('', 'two') == 0
	assert strings.jaro_similarity('three', '') == 0
	assert strings.jaro_similarity('bananna', '') == 0
	assert strings.jaro_similarity('MARTHA', 'MARHTA') == 0.9444444444444445
	assert strings.jaro_similarity('DIXON', 'DICKSONX') == 0.7666666666666666
	assert strings.jaro_similarity('JELLYFISH', 'SMELLYFISH') == 0.8962962962962964
	assert strings.jaro_similarity('a', 'a') == 1
	assert strings.jaro_similarity('a', 'b') == 0
}

fn test_jaro_winkler_similarity() {
	assert strings.jaro_winkler_similarity('', '') == 1
	assert strings.jaro_winkler_similarity('one', 'one') == 1
	assert strings.jaro_winkler_similarity('', 'two') == 0
	assert strings.jaro_winkler_similarity('three', '') == 0
	assert strings.jaro_winkler_similarity('bananna', '') == 0
	assert strings.jaro_winkler_similarity('accomodate', 'accommodate') == 0.9818181818181818
	assert strings.jaro_winkler_similarity('accomodate', 'accompanist') == 0.8672727272727273
	assert strings.jaro_winkler_similarity('untill', 'huntsville') == 0.8666666666666667
	assert strings.jaro_winkler_similarity('wich', 'wichita') == 0.9142857142857143
	assert strings.jaro_winkler_similarity('a', 'a') == 1
}

fn test_jaro_winkler_similarity_counts_only_the_common_prefix() {
	// The prefix bonus stops at the first differing character.
	assert strings.jaro_winkler_similarity('xbcd', 'ybcd') == strings.jaro_similarity('xbcd',
		'ybcd')
	assert strings.jaro_winkler_similarity('xbcd', 'ybcd') == 0.8333333333333334
	assert strings.jaro_winkler_similarity('abxd', 'abyd') == 0.8666666666666667
}

fn test_levenshtein_distance_with_unequal_operand_lengths() {
	short := 'abcdefgh'
	long := short.repeat(64)
	assert strings.levenshtein_distance(long, short) == long.len - short.len
	assert strings.levenshtein_distance(short, long) == long.len - short.len
}

fn test_dice_coefficient_counts_utf8_byte_pairs() {
	expected := f32(4) / 7
	assert strings.dice_coefficient('éaéa', 'aé') == expected
	assert strings.dice_coefficient('aé', 'éaéa') == expected
}

// The similarity scores return f32, so the expected literals carry only the
// precision an f32 can represent.
fn test_levenshtein_distance_percentage_identical_strings_score_one() {
	assert strings.levenshtein_distance_percentage('one', 'one') == 100.0
	assert strings.levenshtein_distance_percentage('kitten', 'kitten') == 100.0
	assert strings.levenshtein_distance_percentage('a', 'a') == 100.0
}

fn test_levenshtein_distance_percentage_both_empty_is_identical() {
	both_empty := strings.levenshtein_distance_percentage('', '')
	assert both_empty == 100.0
}

fn test_levenshtein_distance_percentage_disjoint_strings_score_zero() {
	assert strings.levenshtein_distance_percentage('', 'two') == 0.0
	assert strings.levenshtein_distance_percentage('two', '') == 0.0
	assert strings.levenshtein_distance_percentage('ab', 'cd') == 0.0
}

fn test_levenshtein_distance_percentage_known_pairs() {
	assert strings.levenshtein_distance_percentage('cats', 'hats') == 75.0
	assert strings.levenshtein_distance_percentage('hugs', 'shrugs') == 66.666664
	assert strings.levenshtein_distance_percentage('broom', 'shroom') == 66.666664
	assert strings.levenshtein_distance_percentage('flomax', 'volmax') == 50.0
	assert strings.levenshtein_distance_percentage('kitten', 'sitting') == 57.142853
	assert strings.levenshtein_distance_percentage('one', 'two') == 0.0
}

fn test_levenshtein_distance_percentage_is_symmetric() {
	pairs := [['', 'two'], ['one', 'two'], ['cats', 'hats'], ['hugs', 'shrugs'], ['flomax', 'volmax'],
		['kitten', 'sitting'], ['abcd', 'dcba'], ['bananna', 'banana']]
	for pair in pairs {
		forward := strings.levenshtein_distance_percentage(pair[0], pair[1])
		backward := strings.levenshtein_distance_percentage(pair[1], pair[0])
		assert forward == backward, 'pair ${pair} gave ${forward} and ${backward}'
	}
}

fn test_levenshtein_distance_percentage_matches_the_distance_divisor() {
	pairs := [['one', 'two'], ['cats', 'hats'], ['broom', 'shroom'], ['flomax', 'volmax'],
		['kitten', 'sitting'], ['bus', 'bat'], ['alphabet', 'alphabeta']]
	for pair in pairs {
		distance := f64(strings.levenshtein_distance(pair[0], pair[1]))
		divisor := f64(longer_len(pair[0].len, pair[1].len))
		expected := (1.0 - distance / divisor) * 100.0
		got := f64(strings.levenshtein_distance_percentage(pair[0], pair[1]))
		assert abs_delta(got - expected) < 1e-4, 'pair ${pair}: got ${got}, want ${expected}'
	}
}

fn test_levenshtein_distance_percentage_stays_within_bounds() {
	words := ['', 'a', 'ab', 'kit', 'kitten', 'flomax', 'bananna', 'sitting']
	for left in words {
		for right in words {
			score := strings.levenshtein_distance_percentage(left, right)
			assert score >= 0.0 && score <= 100.0, '(${left}, ${right}) gave ${score}'
		}
	}
}

fn test_dice_coefficient_identical_strings_score_one() {
	assert strings.dice_coefficient('one', 'one') == 1.0
	assert strings.dice_coefficient('a', 'a') == 1.0
	assert strings.dice_coefficient('abcd', 'abcd') == 1.0
}

fn test_dice_coefficient_with_an_empty_operand_is_zero() {
	assert strings.dice_coefficient('', '') == 0.0
	assert strings.dice_coefficient('', 'two') == 0.0
	assert strings.dice_coefficient('two', '') == 0.0
	assert strings.dice_coefficient('bananna', '') == 0.0
}

fn test_dice_coefficient_known_pairs() {
	assert strings.dice_coefficient('one', 'two') == 0.0
	assert strings.dice_coefficient('ab', 'cd') == 0.0
	assert strings.dice_coefficient('cats', 'hats') == 0.6666667
	assert strings.dice_coefficient('hugs', 'shrugs') == 0.5
	assert strings.dice_coefficient('broom', 'shroom') == 0.6666667
	assert strings.dice_coefficient('flomax', 'volmax') == 0.4
	assert strings.dice_coefficient('night', 'nacht') == 0.25
	assert strings.dice_coefficient('aaaa', 'aa') == 0.5
	assert strings.dice_coefficient('aaab', 'aaba') == 0.6666667
}

// A single-character pair can never produce a bigram, so the only way to a
// non-zero score is the `s1 == s2` shortcut.
fn test_dice_coefficient_single_character_pairs() {
	assert strings.dice_coefficient('a', 'a') == 1.0
	assert strings.dice_coefficient('a', 'b') == 0.0
	assert strings.dice_coefficient('x', 'y') == 0.0
}

fn test_dice_coefficient_is_symmetric() {
	pairs := [['', 'two'], ['one', 'two'], ['cats', 'hats'], ['hugs', 'shrugs'], ['flomax', 'volmax'],
		['night', 'nacht'], ['aaaa', 'aa'], ['bananna', 'banana']]
	for pair in pairs {
		forward := strings.dice_coefficient(pair[0], pair[1])
		backward := strings.dice_coefficient(pair[1], pair[0])
		assert forward == backward, 'pair ${pair} gave ${forward} and ${backward}'
	}
}

fn test_dice_coefficient_stays_within_bounds() {
	words := ['', 'a', 'ab', 'abc', 'abcd', 'aaaa', 'night', 'nacht']
	for left in words {
		for right in words {
			score := strings.dice_coefficient(left, right)
			assert score >= 0.0 && score <= 1.0, '(${left}, ${right}) gave ${score}'
		}
	}
}

fn longer_len(a int, b int) int {
	return if a >= b { a } else { b }
}

fn abs_delta(x f64) f64 {
	return if x < 0 { -x } else { x }
}

fn test_get_close_matches_ranking() {
	m := strings.get_close_matches('appel', ['apple', 'pear', 'ape', 'banana'], 60)
	assert m == ['apple', 'ape'], 'matches above cutoff, best first (ties keep order)'
	assert 'banana' !in m, 'unrelated candidates must be filtered by cutoff'
}

fn test_get_close_matches_exact() {
	m := strings.get_close_matches('kitten', ['sitting', 'kitten'], 60)
	assert m == ['kitten'], 'only the exact match clears a 60 cutoff here'
}

fn test_get_close_matches_cutoff_behaviour() {
	all := strings.get_close_matches('abc', ['a', 'ab', 'abcd'], 0)
	assert all == ['abcd', 'ab', 'a'], 'cutoff 0 returns everything, best first'
	zeroresults := strings.get_close_matches('abc', ['a', 'ab', 'abcd'], 99)
	assert zeroresults == [], 'no candidate reaches a 99 cutoff'
}

fn test_get_close_matches_empty() {
	assert strings.get_close_matches('a', []string{}, 60) == []
}

fn test_get_close_matches_equal_scores_keep_order() {
	candidates := ['abd', 'abe', 'abf', 'abg', 'abh', 'abi', 'abj', 'abk', 'abl', 'abm', 'abn',
		'abo', 'abp', 'abq', 'abr', 'abs', 'abt', 'abu', 'abv', 'abw']
	assert strings.get_close_matches('abc', candidates, 60) == candidates
	assert strings.get_close_matches('', ['', 'a'], 100) == ['']
}
