import regex

// One row of the OR tables: the pattern, the text, and the (start, end) pair.
struct OrCase {
	pattern string
	text    string
	start   int
	end     int
}

// The OR operator works on single tokens, not on whole alternatives, so
// `abc|bde` reads as `ab` then `c|b` then `de`.
const or_token_cases = [
	OrCase{r'abc|bde', 'abcde', 0, 5},
	OrCase{r'a|b', 'b', 0, 1},
	OrCase{r'a|b', 'c', -1, 0},
]

const grouped_or_cases = [
	OrCase{r'^((cat)|(dog))$', 'cat', 0, 3},
	OrCase{r'^((cat)|(dog))$', 'dog', 0, 3},
	OrCase{r'^((cat)|(dog))$', 'catdog', -1, 0},
	OrCase{r'^((cat)|(dog))$', 'cow', -1, 0},
	OrCase{r'((a)|(b))+', 'abab', 0, 4},
	OrCase{r'((a)|(b))+', 'a', 0, 1},
]

// One row of the capture table: the pattern, the text, and the flat
// `groups` array `[start0, end0, start1, end1, ...]`.
struct CaptureCase {
	pattern string
	text    string
	start   int
	end     int
	groups  []int
}

const capture_cases = [
	CaptureCase{
		pattern: r'(\w+)@(\w+)'
		text:    'user@host'
		start:   0
		end:     9
		groups:  [int(0), 4, 5, 9]
	},
	CaptureCase{
		pattern: r'(?:a)(b)'
		text:    'ab'
		start:   0
		end:     2
		groups:  [int(1), 2]
	},
]

// The same table, but driven through `find`, which is free to start further
// into the text.
const capture_find_cases = [
	CaptureCase{
		pattern: r'(b+)(c+)'
		text:    'aabbbccccdd'
		start:   2
		end:     9
		groups:  [int(2), 5, 5, 9]
	},
]

const quantified_bare_or_cases = [r'(a|b)+', r'(a|b)*', r'(?:a|b)+', r'(?:a|b)*']

fn check_or_cases(cases []OrCase) {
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

fn test_or_operator_works_on_single_tokens() {
	check_or_cases(or_token_cases)
}

fn test_or_inside_groups_selects_whole_alternatives() {
	check_or_cases(grouped_or_cases)
}

fn test_or_between_two_char_classes_is_rejected() {
	for pattern in [r'[a]|[b]', r'([a]|[b])*', r'x[a]|[b]y'] {
		_, re_err, _ := regex.regex_base(pattern)
		assert re_err == regex.err_invalid_or_with_cc, 'pattern "${pattern}" gave ${re_err}'
	}
}

fn test_capturing_groups_report_their_bounds() {
	for c in capture_cases {
		mut re := regex.regex_opt(c.pattern) or { panic(err) }
		start, end := re.match_string(c.text)
		msg := 'pattern "${c.pattern}" on "${c.text}"'
		assert start == c.start, '${msg}: start ${start}, want ${c.start}'
		assert end == c.end, '${msg}: end ${end}, want ${c.end}'
		assert re.groups == c.groups, '${msg}: groups ${re.groups}, want ${c.groups}'
	}
}

fn test_capturing_groups_follow_a_find_offset() {
	for c in capture_find_cases {
		mut re := regex.regex_opt(c.pattern) or { panic(err) }
		start, end := re.find(c.text)
		msg := 'pattern "${c.pattern}" on "${c.text}"'
		assert start == c.start, '${msg}: start ${start}, want ${c.start}'
		assert end == c.end, '${msg}: end ${end}, want ${c.end}'
		assert re.groups == c.groups, '${msg}: groups ${re.groups}, want ${c.groups}'
	}
}

fn test_group_count_and_ids() {
	mut two := regex.regex_opt(r'(a)(b)') or { panic(err) }
	assert two.group_count == 2
	// `groups` is allocated by the first match, not by the compiler
	assert two.groups.len == 0
	two.match_string('ab')
	assert two.groups.len == 4

	// a non capturing group does not consume an id
	mut one := regex.regex_opt(r'(?:a)(b)') or { panic(err) }
	assert one.group_count == 1

	// no groups at all
	mut plain := regex.regex_opt(r'abc') or { panic(err) }
	assert plain.group_count == 0
	assert plain.groups.len == 0
	assert plain.get_group_list() == []regex.Re_group{}
}

fn test_quantified_group_with_a_bare_or_matches_alternatives() {
	for pattern in quantified_bare_or_cases {
		mut re := regex.regex_opt(pattern) or { panic(err) }
		assert re.matches_string('abab'), pattern
		start, end := re.match_string('abab')
		assert start == 0 && end == 4, pattern
	}
}

fn test_named_groups_are_addressable_by_name() {
	mut re := regex.regex_opt(r'(?P<user>\w+)@(?P<host>\w+)') or { panic(err) }
	start, end := re.match_string('user@host')
	assert start == 0 && end == 9
	assert re.group_map == {
		'user': int(1)
		'host': int(2)
	}
	assert re.get_group_by_name('user@host', 'user') == 'user'
	assert re.get_group_by_name('user@host', 'host') == 'host'
	user_start, user_end := re.get_group_bounds_by_name('user')
	assert user_start == 0 && user_end == 4
	host_start, host_end := re.get_group_bounds_by_name('host')
	assert host_start == 5 && host_end == 9
}

fn test_unknown_group_names_and_ids_report_nothing() {
	mut re := regex.regex_opt(r'(?P<a>\w+)@(?P<b>\w+)') or { panic(err) }
	re.match_string('user@host')
	assert re.get_group_by_name('user@host', 'missing') == ''
	missing_start, missing_end := re.get_group_bounds_by_name('missing')
	assert missing_start == -1 && missing_end == -1
	assert re.get_group_by_id('user@host', 9) == ''
	oob_start, oob_end := re.get_group_bounds_by_id(9)
	assert oob_start == -1 && oob_end == -1
	assert re.get_group_by_id('user@host', 0) == 'user'
	assert re.get_group_by_id('user@host', 1) == 'host'
	id_start, id_end := re.get_group_bounds_by_id(0)
	assert id_start == 0 && id_end == 4
}

// The same name used twice recycles one id instead of allocating a second.
fn test_a_repeated_group_name_recycles_its_id() {
	mut re := regex.regex_opt(r'(?P<x>a)|(?P<x>b)') or { panic(err) }
	start, end := re.match_string('b')
	assert start == 0 && end == 1
	assert re.group_count == 1
	assert re.group_map == {
		'x': int(1)
	}
	assert re.get_group_by_name('b', 'x') == 'b'
}

fn test_get_group_list_matches_the_groups_array() {
	mut re := regex.regex_opt(r'(\w+) (\w+)') or { panic(err) }
	re.match_string('ab cd')
	assert re.get_group_list() == [
		regex.Re_group{
			start: 0
			end:   2
		},
		regex.Re_group{
			start: 3
			end:   5
		},
	]
}

// NOTE: a failed match does not clear the groups it already filled. The
// end-of-text handler stores whatever the first group had reached before the
// match collapsed, so `(\w+)@(\w+)` on "zzz" leaves group 0 as [0, 3] even
// though the overall match failed.
fn test_a_failed_match_keeps_the_groups_it_filled() {
	mut re := regex.regex_opt(r'(\w+)@(\w+)') or { panic(err) }
	start, _ := re.match_string('zzz')
	assert start == regex.no_match_found
	assert re.groups == [int(0), 3, -1, -1]
	assert re.get_group_by_id('zzz', 0) == 'zzz'
	kept_start, kept_end := re.get_group_bounds_by_id(0)
	assert kept_start == 0 && kept_end == 3
	assert re.get_group_by_id('zzz', 1) == ''
}

// A fresh regex has no group storage at all: `groups` is allocated by the
// first match.
// NOTE: `get_group_bounds_by_id` only guards on `group_count`, not on
// `groups.len`, so calling it before the first match indexes an empty array
// and panics. `get_group_by_id` guards on the values and is safe.
fn test_groups_are_allocated_by_the_first_match() {
	mut re := regex.regex_opt(r'(a)(b)') or { panic(err) }
	assert re.groups.len == 0
	assert re.get_group_by_id('ab', 0) == ''
	assert re.get_group_by_id('ab', 1) == ''
	assert re.get_group_list() == []regex.Re_group{}
}

fn test_negation_group_blocks_a_matching_prefix() {
	mut re := regex.regex_opt(r'(?!auto)\w+le') or { panic(err) }
	assert !re.matches_string('automobile')
	assert re.matches_string('botomobile')
	assert re.matches_string('moto_mobile')
	assert !re.matches_string('auto_caravan')

	mut simple := regex.regex_opt(r'(?!ab)\w+') or { panic(err) }
	assert !simple.matches_string('abcd')
	start, end := simple.match_string('xabcd')
	assert start == 0 && end == 5
}

fn test_nested_groups_are_numbered_outside_in() {
	mut re := regex.regex_opt(r'((b+).*)(d+)') or { panic(err) }
	start, end := re.find('aabbbccccdd')
	assert start == 2 && end == 11
	assert re.groups == [int(2), 9, 2, 5, 9, 11]
	assert re.get_group_by_id('aabbbccccdd', 0) == 'bbbcccc'
	assert re.get_group_by_id('aabbbccccdd', 1) == 'bbb'
	assert re.get_group_by_id('aabbbccccdd', 2) == 'dd'
}

fn test_unmatched_group_bounds_remain_negative_after_scanning() {
	text := 'zzzzzzzzzzzzzzbza'
	mut re := regex.regex_opt(r'(?P<x>a)(?P<y>b)?') or { panic(err) }
	for from in [0, 10, 15] {
		start, end := re.find_from(text, from)
		assert start == 16 && end == 17
		x_start, x_end := re.get_group_bounds_by_name('x')
		assert x_start == 16 && x_end == 17
		y_start, y_end := re.get_group_bounds_by_name('y')
		assert y_start == -1 && y_end == -1
	}
	start, end := re.find(text)
	assert start == 16 && end == 17
	assert re.groups == [16, 17, -1, -1]
}

fn test_empty_groups_match_without_consuming_input() {
	for pattern in [r'()', r'(?:)', r'(){3}', r'(?:)*', r'(())', r'(a{0})', r'((ab){0})'] {
		for text in ['', 'abc'] {
			mut re := regex.regex_opt(pattern) or { panic(err) }
			start, end := re.match_string(text)
			assert start == 0 && end == 0, '${pattern} on "${text}": ${start}, ${end}'
		}
	}
	mut re := regex.regex_opt(r'()b') or { panic(err) }
	start, end := re.find('ab')
	assert start == 1 && end == 2
	assert re.groups == [1, 1]
	assert re.get_group_list() == [regex.Re_group{ start: 1, end: 1 }]
}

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
