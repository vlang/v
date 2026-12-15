import regex

// One row of the quantifier tables: the pattern, the text, and the
// (start, end) pair the matcher must report.
struct QuantCase {
	pattern string
	text    string
	start   int
	end     int
}

const short_quantifier_cases = [
	QuantCase{r'a?b', 'ab', 0, 2},
	QuantCase{r'a?b', 'b', 0, 1},
	QuantCase{r'a?b', 'aab', -1, 1},
	QuantCase{r'a+b', 'ab', 0, 2},
	QuantCase{r'a+b', 'aaab', 0, 4},
	QuantCase{r'a+b', 'b', -1, 0},
	QuantCase{r'a*b', 'b', 0, 1},
	QuantCase{r'a*b', 'aaab', 0, 4},
]

const bounded_quantifier_cases = [
	QuantCase{r'ab{2}', 'ab', -1, 2},
	QuantCase{r'ab{2}', 'abb', 0, 3},
	QuantCase{r'ab{2}', 'abbb', 0, 3},
	QuantCase{r'ab{2,}', 'ab', -1, 2},
	QuantCase{r'ab{2,}', 'abbb', 0, 4},
	QuantCase{r'ab{,2}', 'a', 0, 1},
	QuantCase{r'ab{,2}', 'abb', 0, 3},
	QuantCase{r'ab{,2}', 'abbb', 0, 3},
	QuantCase{r'ab{2,3}', 'ab', -1, 2},
	QuantCase{r'ab{2,3}', 'abb', 0, 3},
	QuantCase{r'ab{2,3}', 'abbb', 0, 4},
	QuantCase{r'a{0}b', 'b', 0, 1},
]

// The lazy flag only exists for the `{n,m}` form: `{2,4}?` stops at the
// minimum, while `{2,4}` runs to the maximum.
const lazy_quantifier_cases = [
	QuantCase{r'a{2,4}?', 'aaaa', 0, 2},
	QuantCase{r'a{2,4}', 'aaaa', 0, 4},
	QuantCase{r'a{,3}?', 'aaa', 0, 1},
	QuantCase{r'a{,3}', 'aaaaa', 0, 3},
	QuantCase{r'a{2,}?', 'aaaa', 0, 2},
	QuantCase{r'(ab){1,3}?', 'ababab', 0, 2},
	QuantCase{r'(ab){1,3}', 'ababab', 0, 6},
]

// A quantifier can be attached to any token kind, not only to a simple char.
const quantifiable_token_cases = [
	QuantCase{r'[ab]{2}', 'abab', 0, 2},
	QuantCase{r'[ab]{2}', 'a', -1, 1},
	QuantCase{r'\d{2}', '123', 0, 2},
	QuantCase{r'\w{3}', 'abcd', 0, 3},
	QuantCase{r'.{2}', 'abc', 0, 2},
	QuantCase{r'.{2}', 'a\nbc', 0, 2},
	QuantCase{r'(ab){2}', 'ababab', 0, 4},
	QuantCase{r'(ab){2}', 'abab', 0, 4},
	QuantCase{r'(ab){2}', 'ab', -1, 2},
]

const invalid_quantifier_patterns = [
	r'a??',
	r'a**',
	r'a*+',
	r'a++',
	r'a+*',
	r'a?*',
	r'a?+',
	r'a{2}{3}',
	r'a{2}*',
	r'a{2}+',
	r'a{2}??',
	// lazy short quantifiers are rejected, only `{n,m}?` carries the flag
	r'a*?',
	r'a+?',
	r'.+?',
	r'\d+?',
	r'[ab]+?',
	r'(ab)+?',
	r'(ab)*?',
	// unterminated or non numeric bounds
	r'a{',
	r'a{1',
	r'a{,',
	r'a{}',
	r'a{a}',
	r'a{1,2',
]

fn check_quantifier_cases(cases []QuantCase) {
	mut re := regex.RE{}
	for c in cases {
		if re.prog_len == 0 || re.query != c.pattern {
			re = regex.regex_opt(c.pattern) or { panic(err) }
		}
		start, end := re.match_string(c.text)
		msg := 'pattern "${c.pattern}" on "${c.text}"'
		assert start == c.start, '${msg}: start ${start}, want ${c.start}'
		assert end == c.end, '${msg}: end ${end}, want ${c.end}'
	}
}

fn test_short_quantifiers() {
	check_quantifier_cases(short_quantifier_cases)
}

fn test_bounded_quantifiers() {
	check_quantifier_cases(bounded_quantifier_cases)
}

fn test_lazy_quantifiers_stop_at_the_minimum() {
	check_quantifier_cases(lazy_quantifier_cases)
}

fn test_quantifiers_apply_to_every_token_kind() {
	check_quantifier_cases(quantifiable_token_cases)
}

fn test_invalid_quantifier_sequences_are_syntax_errors() {
	for pattern in invalid_quantifier_patterns {
		_, re_err, _ := regex.regex_base(pattern)
		assert re_err == regex.err_syntax_error, 'pattern "${pattern}" gave ${re_err}'
	}
}

// `{n,m}` bounds are parsed as plain integers, so a minimum above the maximum
// or a bound far past any input length compiles without complaint.
fn test_inverted_and_huge_bounds_compile() {
	mut inverted := regex.regex_opt(r'a{3,2}') or { panic(err) }
	assert !inverted.matches_string('aa')

	mut huge := regex.regex_opt(r'a{999999999999}') or { panic(err) }
	assert !huge.matches_string('aa')
}

fn test_zero_width_quantifier_does_not_consume_input() {
	for pattern in [r'a{0}', r'.{0}', r'\w{0}', r'[ab]{0}', r'(ab){0}'] {
		mut re := regex.regex_opt(pattern) or { panic(err) }
		for text in ['', 'a', 'aaa', 'b']! {
			start, end := re.match_string(text)
			assert start == 0 && end == 0, '${pattern} on "${text}": ${start}, ${end}'
			found_start, found_end := re.find(text)
			assert found_start == 0 && found_end == 0
		}
	}
	mut middle := regex.regex_opt(r'a{0}b') or { panic(err) }
	start, end := middle.match_string('ab')
	assert start == -1 && end == 0
	found_start, found_end := middle.find('ab')
	assert found_start == 1 && found_end == 2
	ok_start, ok_end := middle.match_string('b')
	assert ok_start == 0 && ok_end == 1
}

// A quantifier cannot be used at all in front of the first token: `pc > 0` is
// false there, so `*a` compiles as a literal `*` followed by `a`.
fn test_leading_quantifier_is_a_literal_character() {
	for pattern in [r'*a', r'+a', r'?a', r'|a'] {
		_, re_err, _ := regex.regex_base(pattern)
		assert re_err == regex.compile_ok, 'pattern "${pattern}" gave ${re_err}'
	}
	mut re := regex.regex_opt(r'*a') or { panic(err) }
	start, end := re.match_string('*a')
	assert start == 0 && end == 2
	assert !re.matches_string('a')
}

fn test_greedy_star_runs_to_the_last_possible_match() {
	mut re := regex.regex_opt(r'a.*b') or { panic(err) }
	start, end := re.match_string('axbxb')
	assert start == 0 && end == 3
}

fn test_zero_repeat_tokens_do_not_control_lookahead() {
	for pattern in [r'.*a{0}', r'.*(ab){0}', r'.*[ab]{0}', r'.*\w{0}', r'[b]*a{0}', r'[b]*(ab){0}',
		r'\w*a{0}', r'\w*(ab){0}'] {
		mut re := regex.regex_opt(pattern)!
		start, end := re.match_string('bbb')
		assert start == 0 && end == 3, '${pattern}: ${start}, ${end}'
	}
}

fn test_large_empty_group_minimum_does_not_repeat_the_body() {
	for pattern in [r'(a{0}){1000000000}', r'((a{0})){1000000000}'] {
		mut re := regex.regex_opt(pattern)!
		start, end := re.match_string('')
		assert start == 0 && end == 0, '${pattern}: ${start}, ${end}'
	}
}

struct AlternationBoundaryCase {
	pattern string
	input   string
	start   int
	end     int
}

fn test_alternation_repetition_boundaries_and_utf8() {
	cases := [
		AlternationBoundaryCase{'a|b|c|d', 'xxdyy', 2, 3},
		AlternationBoundaryCase{'(a|b){2,3}', 'abac', 0, 3},
		AlternationBoundaryCase{'(a|b)*z', 'z', 0, 1},
		AlternationBoundaryCase{'(a|b)*z', 'abaz', 0, 4},
		// Reluctant repetition keeps the existing minimum-only continuation behavior.
		AlternationBoundaryCase{'(a|b){1,3}?z', 'abz', 1, 3},
		AlternationBoundaryCase{'(é|😀)+', 'é😀x', 0, 6},
		AlternationBoundaryCase{'((ab)|(cd)){2}', 'abcdx', 0, 4},
		AlternationBoundaryCase{'((ab)|(cd)){2,3}', 'abcdabx', 0, 6},
	]!
	for item in cases {
		mut re := regex.regex_opt(item.pattern)!
		start, end := re.find(item.input)
		assert start == item.start, '${item.pattern} on ${item.input}'
		assert end == item.end, '${item.pattern} on ${item.input}'
	}
	mut re := regex.regex_opt('(a|b){2}z')!
	start, _ := re.find('az')
	assert start == -1
}

fn test_alternation_chain_matches_every_branch() {
	for pattern in ['a|b|c', 'c|b|a', '(a)|(b)|(c)']! {
		mut re := regex.regex_opt(pattern)!
		for input in ['a', 'b', 'c']! {
			start, end := re.find(input)
			assert start == 0, '${pattern} on ${input}'
			assert end == input.len
		}
	}
}

fn test_quantified_alternation_preserves_previous_matches() {
	mut repeated := regex.regex_opt('(a|b)+')!
	for input in ['a', 'b', 'ab', 'baaba']! {
		start, end := repeated.find(input)
		assert start == 0
		assert end == input.len
	}
	mut re := regex.regex_opt('d(a|b)+z')!
	start, end := re.find('xxdabbazyy')
	assert start == 2
	assert end == 8
	assert re.get_group_by_id('xxdabbazyy', 0) == 'a'
	not_found, _ := re.find('dcz')
	assert not_found == -1
}

fn test_alternation_keeps_documented_token_semantics() {
	mut re := regex.regex_opt('(cat|dog)')!
	for input in ['catog', 'cadog']! {
		start, end := re.find(input)
		assert start == 0
		assert end == input.len
	}
	for input in ['cat', 'dog']! {
		start, _ := re.find(input)
		assert start == -1
	}
	mut grouped := regex.regex_opt('((cat)|(dog))+')!
	start, end := grouped.find('dogcat')
	assert start == 0
	assert end == 6
}
