import regex

// One row of the error table: the pattern, the error code `regex_base` must
// report, and the offset in the pattern it must point at.
struct ErrCase {
	pattern string
	code    int
	pos     int
}

const err_cases = [
	// consecutive dots are rejected, use a quantifier instead
	ErrCase{r'..', regex.err_consecutive_dots, 1},
	ErrCase{r'a..b', regex.err_consecutive_dots, 2},
	// OR between two char classes
	ErrCase{r'[a]|[b]', regex.err_invalid_or_with_cc, 3},
	ErrCase{r'([a]|[b])*', regex.err_invalid_or_with_cc, 4},
	// unbalanced groups, in both directions
	ErrCase{r'(a', regex.err_group_not_balanced, 2},
	ErrCase{r'a)', regex.err_group_not_balanced, 2},
	ErrCase{r'((a)', regex.err_group_not_balanced, 2},
	// quantifier on a negation group
	ErrCase{r'(?!a)+', regex.err_neg_group_quantifier, 5},
	ErrCase{r'(?!a)*', regex.err_neg_group_quantifier, 5},
	// unsupported question mark group syntax
	ErrCase{r'(?x)a', regex.err_group_qm_notation, 2},
	ErrCase{r'(?)a', regex.err_group_qm_notation, 2},
	ErrCase{r'(?<n>a)', regex.err_group_qm_notation, 2},
	// unsupported backslash escapes
	ErrCase{r'\b', regex.err_syntax_error, 2},
	ErrCase{r'\q', regex.err_syntax_error, 2},
	ErrCase{r'\n', regex.err_syntax_error, 2},
	ErrCase{r'\', regex.err_syntax_error, 1},
	// unterminated char class
	ErrCase{r'[a', regex.err_syntax_error, 0},
	ErrCase{r'[]', regex.err_syntax_error, 0},
	// malformed {} bounds
	ErrCase{r'a{', regex.err_syntax_error, 1},
	ErrCase{r'a{1', regex.err_syntax_error, 1},
	ErrCase{r'a{,', regex.err_syntax_error, 1},
	ErrCase{r'a{}', regex.err_syntax_error, 1},
	// OR at the very end of the program
	ErrCase{r'a|', regex.err_syntax_error, 1},
]

fn test_invalid_patterns_report_the_expected_error_code() {
	for c in err_cases {
		_, re_err, err_pos := regex.regex_base(c.pattern)
		assert re_err == c.code, 'pattern "${c.pattern}": got ${re_err}, want ${c.code}'
		assert err_pos == c.pos, 'pattern "${c.pattern}": error at ${err_pos}, want ${c.pos}'
	}
}

// `compile_opt` wraps the same code in an `IError`, and formats a caret under
// the offending column of the query.
fn test_compile_opt_returns_a_coded_error_with_a_caret() {
	regex.regex_opt(r'ab[cd') or {
		assert err.code() == regex.err_syntax_error
		assert err.msg() == '\nquery: ab[cd\nerr  : --^\nERROR: err_syntax_error\n'
		return
	}
	assert false, 'expected the pattern to fail'
}

fn test_get_parse_error_string_names_every_code() {
	codes := [regex.compile_ok, regex.no_match_found, regex.err_char_unknown, regex.err_undefined,
		regex.err_internal_error, regex.err_cc_alloc_overflow, regex.err_syntax_error,
		regex.err_groups_overflow, regex.err_groups_max_nested, regex.err_group_not_balanced,
		regex.err_group_qm_notation, regex.err_invalid_or_with_cc, regex.err_neg_group_quantifier,
		regex.err_consecutive_dots]
	names := ['compile_ok', 'no_match_found', 'err_char_unknown', 'err_undefined', 'err_internal_error',
		'err_cc_alloc_overflow', 'err_syntax_error', 'err_groups_overflow', 'err_groups_max_nested',
		'err_group_not_balanced', 'err_group_qm_notation', 'err_invalid_or_with_cc',
		'err_neg_group_quantifier', 'err_consecutive_dots']
	mut re := regex.new()
	for i, code in codes {
		assert re.get_parse_error_string(code) == names[i], 'code ${code}'
	}
	assert re.get_parse_error_string(-99) == 'err_unknown'
}

fn test_error_constants_have_documented_values() {
	assert regex.compile_ok == 0
	assert regex.no_match_found == -1
	assert regex.err_char_unknown == -2
	assert regex.err_undefined == -3
	assert regex.err_internal_error == -4
	assert regex.err_cc_alloc_overflow == -5
	assert regex.err_syntax_error == -6
	assert regex.err_groups_overflow == -7
	assert regex.err_groups_max_nested == -8
	assert regex.err_group_not_balanced == -9
	assert regex.err_group_qm_notation == -10
	assert regex.err_invalid_or_with_cc == -11
	assert regex.err_neg_group_quantifier == -12
	assert regex.err_consecutive_dots == -13
}

// `regex_base` and `regex_opt` share `impl_compile`, so they must agree on
// which patterns compile, and `regex_opt`'s error code must be the one
// `regex_base` reported.
fn test_regex_opt_and_regex_base_agree_on_every_pattern() {
	good := [r'abc', r'\d+', r'^a$', r'[a-z]+', r'(a)(b)', r'(?:a)', r'(?P<n>a)', r'a{2,3}?', r'(?!a)\w+',
		r'a|b', r'\.']
	bad := [r'..', r'[a]|[b]', r'(a', r'a)', r'(?!a)+', r'(?x)a', r'\b', r'[a', r'a{', r'a|']
	for pattern in good {
		_, re_err, _ := regex.regex_base(pattern)
		assert re_err == regex.compile_ok, 'pattern "${pattern}" gave ${re_err}'
		regex.regex_opt(pattern) or { assert false, 'pattern "${pattern}" was rejected' }
	}
	for pattern in bad {
		_, re_err, _ := regex.regex_base(pattern)
		assert re_err != regex.compile_ok, 'pattern "${pattern}" unexpectedly compiled'
		regex.regex_opt(pattern) or {
			assert err.code() == re_err, 'pattern "${pattern}": regex_opt gave ${err.code()}, regex_base gave ${re_err}'
			continue
		}
		assert false, 'pattern "${pattern}" unexpectedly compiled'
	}
}

fn test_new_then_compile_opt_behaves_like_regex_opt() {
	mut re := regex.new()
	re.compile_opt(r'\d+') or { panic(err) }
	assert re.matches_string('123')
	assert !re.matches_string('abc')
	re.compile_opt(r'a{') or {
		assert err.code() == regex.err_syntax_error
		return
	}
	assert false, 'expected the second pattern to fail'
}

fn test_module_constants() {
	assert regex.v_regex_version == '1.0 alpha'
	assert regex.max_code_len == 256
	assert regex.max_quantifier == 1073741824
	assert regex.spaces == [` `, `\t`, `\n`, `\r`, `\v`, `\f`]
	assert regex.new_line_list == [`\n`, `\r`]
}

// One row of the anchor tables: a pattern, the text it runs against, and the
// (start, end) pair the matcher must report.
struct ScanCase {
	pattern string
	text    string
	start   int
	end     int
}

// `match_string` is anchored at offset 0: the pattern has to match from the
// first byte, and `^`/`$` are the only way to widen that.
const anchored_match_cases = [
	ScanCase{r'^abc$', 'abc', 0, 3},
	ScanCase{r'^abc$', 'abcd', -1, 0},
	ScanCase{r'abc', 'abc', 0, 3},
	ScanCase{r'abc', 'xabc', -1, 0},
	ScanCase{r'^abc', 'abc', 0, 3},
	ScanCase{r'^abc', 'xabc', -1, 0},
	ScanCase{r'abc$', 'abc', 0, 3},
	ScanCase{r'abc$', 'abcx', -1, 0},
	// `$` is satisfied by the position right before a trailing newline
	ScanCase{r'^abc$', 'abc\n', 0, 3},
	ScanCase{r'^', 'abc', 0, 0},
	ScanCase{r'$', 'abc', -1, 0},
	// `^` and `$` are only anchors at the two ends of the pattern
	ScanCase{r'a$b', 'a$b', 0, 3},
	ScanCase{r'a^b', 'a$b', -1, 1},
	ScanCase{r'a', 'aaa', 0, 1},
	ScanCase{r'\w+$', 'ab\ncd', 0, 2},
]

// `find` scans forward from offset 0 until the pattern matches, so the same
// pattern that refuses `match_string` can succeed here.
const find_match_cases = [
	ScanCase{r'abc', 'xabcx', 1, 4},
	ScanCase{r'abc$', 'xabc', 1, 4},
	ScanCase{r'abc$', 'abcx', -1, -1},
	ScanCase{r'^abc', 'xabc', -1, -1},
	ScanCase{r'^abc$', 'abcd', -1, -1},
	ScanCase{r'a', 'aaa', 0, 1},
	ScanCase{r'\w+$', 'one two\n', 4, 7},
]

const find_all_cases = [
	ScanCase{r'\d+', 'abcd 1234 efgh', 0, 0},
	ScanCase{r'a*', 'aaa', 0, 0},
	ScanCase{r'a*', 'b', 0, 0},
	ScanCase{r'a*', '', 0, 0},
	ScanCase{r',', 'a,b,,c', 0, 0},
]

const find_all_expected = [
	[int(5), 9],
	[int(0), 3, 3, 3],
	[int(0), 0, 1, 1],
	[int(0), 0],
	[int(1), 2, 3, 4, 4, 5],
]

const find_all_str_expected = [
	['1234'],
	['aaa', ''],
	['', ''],
	[''],
	[',', ',', ','],
]

// One row of the `find_from` table: where to start scanning, and the
// (start, end) pair that must come back.
struct FromCase {
	from       int
	want_start int
	want_end   int
}

const find_from_cases = [
	FromCase{-1, -1, -1},
	FromCase{0, 0, 3},
	FromCase{2, 2, 3},
	FromCase{3, -1, -1},
	FromCase{9, -1, -1},
]

// Adjacent rows can share a pattern because each search resets the match state.
fn compile_scan_pattern(mut re regex.RE, pattern string) {
	if re.prog_len == 0 || re.query != pattern {
		re = regex.regex_opt(pattern) or { panic(err) }
	}
}

fn test_match_string_is_anchored_at_the_start_of_the_text() {
	mut re := regex.RE{}
	for c in anchored_match_cases {
		compile_scan_pattern(mut re, c.pattern)
		start, end := re.match_string(c.text)
		msg := 'pattern "${c.pattern}" on "${c.text}"'
		assert start == c.start, '${msg}: start ${start}, want ${c.start}'
		assert end == c.end, '${msg}: end ${end}, want ${c.end}'
	}
}

fn test_find_scans_forward_from_offset_zero() {
	mut re := regex.RE{}
	for c in find_match_cases {
		compile_scan_pattern(mut re, c.pattern)
		start, end := re.find(c.text)
		msg := 'pattern "${c.pattern}" on "${c.text}"'
		assert start == c.start, '${msg}: start ${start}, want ${c.start}'
		assert end == c.end, '${msg}: end ${end}, want ${c.end}'
	}
}

fn test_matches_string_agrees_with_match_string() {
	mut re := regex.RE{}
	for c in anchored_match_cases {
		compile_scan_pattern(mut re, c.pattern)
		assert re.matches_string(c.text) == (c.start >= 0), 'pattern "${c.pattern}" on "${c.text}"'
	}
}

fn test_find_all_returns_start_end_pairs() {
	mut re := regex.RE{}
	for i, c in find_all_cases {
		compile_scan_pattern(mut re, c.pattern)
		assert re.find_all(c.text) == find_all_expected[i], 'pattern "${c.pattern}" on "${c.text}"'
	}
}

fn test_find_all_str_returns_the_matched_substrings() {
	mut re := regex.RE{}
	for i, c in find_all_cases {
		compile_scan_pattern(mut re, c.pattern)
		assert re.find_all_str(c.text) == find_all_str_expected[i], 'pattern "${c.pattern}" on "${c.text}"'
	}
}

// `find_all_str` must report exactly the text between each (start, end) pair
// that `find_all` reports, for every shape of pattern.
fn test_find_all_str_agrees_with_find_all_indexes() {
	patterns := [r'\d+', r'\a+', r'a*', r',', r'\s', r'(ab)+', r'x', r'[ab]']
	texts := ['', 'a', 'ab 12 cd', 'a,b,,c', 'abab', '   ', 'xyz']
	for pattern in patterns {
		mut re := regex.regex_opt(pattern) or { panic(err) }
		for text in texts {
			indexes := re.find_all(text)
			strs := re.find_all_str(text)
			mut rebuilt := []string{cap: indexes.len / 2}
			for i := 0; i < indexes.len; i += 2 {
				rebuilt << text#[indexes[i]..indexes[i + 1]]
			}
			assert rebuilt == strs, 'pattern "${pattern}" on "${text}": find_all ${indexes} vs find_all_str ${strs}'
		}
	}
}

fn test_find_from_start_index() {
	mut re := regex.regex_opt(r'\d+') or { panic(err) }
	for c in find_from_cases {
		start, end := re.find_from('123', c.from)
		msg := '\\d+ on "123" from ${c.from}'
		assert start == c.want_start, '${msg}: start ${start}, want ${c.want_start}'
		assert end == c.want_end, '${msg}: end ${end}, want ${c.want_end}'
	}
}

fn test_find_all_is_bounded_by_the_start_anchor() {
	mut re := regex.regex_opt(r'^\w+$') or { panic(err) }
	assert re.find_all('one\ntwo') == [0, 3]

	mut unanchored := regex.regex_opt(r'\w+') or { panic(err) }
	assert unanchored.find_all('one\ntwo') == [0, 3, 4, 7]
}

// A zero-length match is still a match: `a*` reports one empty span per
// position, which is what makes `find_all` count the input length.
fn test_zero_length_matches_are_reported_for_every_position() {
	mut re := regex.regex_opt(r'a*') or { panic(err) }
	assert re.find_all('') == [0, 0]
	assert re.find_all('b') == [0, 0, 1, 1]
	assert re.find_all_str('') == ['']
	assert re.find_all_str('b') == ['', '']
	empty_start, empty_end := re.find('')
	assert empty_start == 0 && empty_end == 0
	b_start, b_end := re.find('b')
	assert b_start == 0 && b_end == 0
	from_start, from_end := re.find_from('b', 1)
	assert from_start == 1 && from_end == 1
	assert re.matches_string('b')
}

// `\d+` cannot match the empty string, so every finder must come back empty
// rather than reporting a zero-width span at the end.
fn test_no_match_is_reported_without_a_zero_length_span() {
	mut re := regex.regex_opt(r'\d+') or { panic(err) }
	match_start, match_end := re.match_string('')
	assert match_start == -1 && match_end == 0
	find_start, find_end := re.find('')
	assert find_start == -1 && find_end == -1
	assert re.find_all('') == []int{}
	assert re.find_all_str('') == []string{}
}

fn test_repeated_use_of_one_regex_object_is_stable() {
	mut re := regex.regex_opt(r'(\w+) (\w+)') or { panic(err) }
	first_start, first_end := re.match_string('ab cd')
	assert first_start == 0 && first_end == 5
	assert re.groups == [0, 2, 3, 5]
	second_start, second_end := re.match_string('ef gh')
	assert second_start == 0 && second_end == 5
	assert re.groups == [0, 2, 3, 5]
}

// One row of the replace tables: the pattern, the input, the replacement
// template, and the resulting string.
struct ReplaceCase {
	pattern string
	text    string
	repl    string
	want    string
	n       int
}

// `\0` in the template is the whole match, `\1`..`\9` are group 1..9, and a
// lone backslash is a literal one. An out of range group substitutes nothing.
const replace_cases = [
	ReplaceCase{
		pattern: r'(\d+)'
		text:    'abc 123 def'
		repl:    r'[\0]'
		want:    'abc [123] def'
	},
	ReplaceCase{
		pattern: r'(a\w) '
		text:    'Today is a good day.'
		repl:    r'[\0] '
		want:    'Tod[ay] is a good day.'
	},
	ReplaceCase{
		pattern: r'(a\w) '
		text:    'Today is a good day.'
		repl:    r'[\1] '
		want:    'Tod[] is a good day.'
	},
	ReplaceCase{
		pattern: r'(a)(\w) '
		text:    'Today is a good day.'
		repl:    r'[\0_\1] '
		want:    'Tod[a_y] is a good day.'
	},
	ReplaceCase{
		pattern: r'(a)\w '
		text:    'Today is a good day.'
		repl:    r'[\9] '
		want:    'Tod[] is a good day.'
	},
	ReplaceCase{
		pattern: r'\d'
		text:    'a1b2'
		repl:    r'\'
		want:    r'a\b\'
	},
	ReplaceCase{
		pattern: r'\d+'
		text:    'no digits here'
		repl:    '#'
		want:    'no digits here'
	},
]

// `replace_simple` is `replace` without template parsing, so `\0` stays
// literal text.
const replace_simple_cases = [
	ReplaceCase{
		pattern: r'(pi?(ba)+o)'
		text:    'oggi pibao di pbababao'
		repl:    'CIAO'
		want:    'oggi CIAO di CIAO'
	},
	ReplaceCase{
		pattern: r'[Tt]o\w+'
		text:    'Today and tomorrow.'
		repl:    'X'
		want:    'X and X.'
	},
	ReplaceCase{
		pattern: r'\d+'
		text:    'no digits'
		repl:    '#'
		want:    'no digits'
	},
	ReplaceCase{
		pattern: r'\d'
		text:    'a1b2'
		repl:    r'[\0]'
		want:    r'a[\0]b[\0]'
	},
]

// `replace_n` takes a positive count from the left, a negative one from the
// right, and 0 to do nothing. A count past the number of matches replaces all.
const replace_n_cases = [
	ReplaceCase{
		pattern: r'\d+'
		text:    'a 1 b 22 c 333'
		repl:    '#'
		want:    'a 1 b 22 c 333'
		n:       0
	},
	ReplaceCase{
		pattern: r'\d+'
		text:    'a 1 b 22 c 333'
		repl:    '#'
		want:    'a # b 22 c 333'
		n:       1
	},
	ReplaceCase{
		pattern: r'\d+'
		text:    'a 1 b 22 c 333'
		repl:    '#'
		want:    'a # b # c 333'
		n:       2
	},
	ReplaceCase{
		pattern: r'\d+'
		text:    'a 1 b 22 c 333'
		repl:    '#'
		want:    'a # b # c #'
		n:       3
	},
	ReplaceCase{
		pattern: r'\d+'
		text:    'a 1 b 22 c 333'
		repl:    '#'
		want:    'a # b # c #'
		n:       9
	},
	ReplaceCase{
		pattern: r'\d+'
		text:    'a 1 b 22 c 333'
		repl:    '#'
		want:    'a 1 b 22 c #'
		n:       -1
	},
	ReplaceCase{
		pattern: r'\d+'
		text:    'a 1 b 22 c 333'
		repl:    '#'
		want:    'a 1 b # c #'
		n:       -2
	},
	ReplaceCase{
		pattern: r'\d+'
		text:    'a 1 b 22 c 333'
		repl:    '#'
		want:    'a # b # c #'
		n:       -9
	},
]

// One row of the split tables: the pattern, the input, and the sections.
struct SplitCase {
	pattern string
	text    string
	want    []string
}

const split_cases = [
	SplitCase{
		pattern: r'-+'
		text:    'one--two---three'
		want:    ['one', 'two', 'three']
	},
	SplitCase{
		pattern: r','
		text:    'a,b,c'
		want:    ['a', 'b', 'c']
	},
	SplitCase{
		pattern: r'\s'
		text:    'a b c'
		want:    ['a', 'b', 'c']
	},
	SplitCase{
		pattern: r'\d'
		text:    '1234'
		want:    ['', '', '', '', '']
	},
	SplitCase{
		pattern: r'-'
		text:    '-a'
		want:    ['', 'a']
	},
	SplitCase{
		pattern: r'-'
		text:    'a-'
		want:    ['a', '']
	},
	SplitCase{
		pattern: r'-'
		text:    'a-b'
		want:    ['a', 'b']
	},
	// no match: the whole input is the only section
	SplitCase{
		pattern: r'\d'
		text:    'foobar'
		want:    ['foobar']
	},
	// a pattern that can only match the empty string splits per character
	SplitCase{
		pattern: r'-*'
		text:    'ab'
		want:    ['a', 'b']
	},
]

const split_texts = ['', 'a', 'ab 12 cd', 'a,b,,c', 'abab', '   ', 'x--y', 'one two three']

fn test_replace_expands_group_references() {
	for c in replace_cases {
		re := regex.regex_opt(c.pattern) or { panic(err) }
		assert re.replace(c.text, c.repl) == c.want, 'pattern "${c.pattern}" repl "${c.repl}" on "${c.text}"'
	}
}

fn test_replace_simple_does_not_parse_templates() {
	for c in replace_simple_cases {
		mut re := regex.regex_opt(c.pattern) or { panic(err) }
		assert re.replace_simple(c.text, c.repl) == c.want, 'pattern "${c.pattern}" repl "${c.repl}" on "${c.text}"'
	}
}

fn test_replace_n_counts_from_either_end() {
	mut re := regex.regex_opt(r'\d+') or { panic(err) }
	for c in replace_n_cases {
		assert re.replace_n(c.text, c.repl, c.n) == c.want, 'pattern "${c.pattern}" count ${c.n}'
	}
}

fn test_replaces_over_the_same_sets_agree() {
	// with no group reference in the template, `replace` and `replace_simple`
	// must produce the same string
	for c in replace_simple_cases {
		mut re := regex.regex_opt(c.pattern) or { panic(err) }
		if c.repl.contains('\\') {
			continue
		}
		assert re.replace(c.text, c.repl) == re.replace_simple(c.text, c.repl), 'pattern "${c.pattern}"'
	}
}

// For a separator that cannot match the empty string, `split` must return
// exactly one more section than `find_all_str` found separators, and joining
// the sections back must give the input with the separators removed.
fn test_split_and_find_all_str_agree() {
	pairs := [
		SplitCase{r'-+', 'one--two---three', ['one', 'two', 'three']},
		SplitCase{r',', 'a,b,c', ['a', 'b', 'c']},
		SplitCase{r'\s', 'a b c', ['a', 'b', 'c']},
		SplitCase{r'\d', '1234', ['', '', '', '', '']},
		SplitCase{r'\d', 'foobar', ['foobar']},
	]
	for c in pairs {
		mut re := regex.regex_opt(c.pattern) or { panic(err) }
		sections := re.split(c.text)
		found := re.find_all_str(c.text)
		assert sections == c.want, 'pattern "${c.pattern}" on "${c.text}": ${sections}'
		assert sections.len == found.len + 1, 'pattern "${c.pattern}" on "${c.text}": ${sections.len} sections for ${found.len} separators'
		assert sections.join('') == c.want.join(''), 'pattern "${c.pattern}" on "${c.text}"'
	}
}

fn test_split_matches_the_expected_sections() {
	for c in split_cases {
		mut re := regex.regex_opt(c.pattern) or { panic(err) }
		assert re.split(c.text) == c.want, 'pattern "${c.pattern}" on "${c.text}"'
	}
}

// An empty input still splits: `find_all` is empty, so the single section is
// the empty string itself.
fn test_split_on_an_empty_input() {
	mut re := regex.regex_opt(r'\d+') or { panic(err) }
	assert re.split('') == ['']
	assert re.find_all('') == []int{}
}

fn test_split_on_text_without_the_separator_is_a_single_section() {
	mut re := regex.regex_opt(r'ZZZ') or { panic(err) }
	for text in split_texts {
		assert re.split(text) == [text], 'text "${text}"'
	}
}

// The callback receives the live regex and the match bounds, so it can read
// the captures recorded for the match it is being asked about, and fall back
// to the matched text when the pattern has no groups at all.
fn widen_repl(re regex.RE, in_txt string, start int, end int) string {
	group := re.get_group_by_id(in_txt, 0)
	return '[' + if group.len > 0 { group } else { in_txt[start..end] } + ']'
}

fn upper_repl(re regex.RE, in_txt string, start int, end int) string {
	group := re.get_group_by_id(in_txt, 0)
	return (if group.len > 0 { group } else { in_txt[start..end] }).to_upper()
}

// `replace_by_fn` gets the regex, the whole input and the match bounds, and
// its return value is spliced in for every non overlapping match.
fn test_replace_by_fn_uses_the_match_bounds() {
	mut words := regex.regex_opt(r'([a-z]+)') or { panic(err) }
	assert words.replace_by_fn('ab 12 cd', widen_repl) == '[ab] 12 [cd]'
	assert words.replace_by_fn('ab 12 cd', upper_repl) == 'AB 12 CD'
}

// With no match the callback is never called and the input is returned as is.
fn test_replace_by_fn_with_no_match_returns_the_input() {
	mut re := regex.regex_opt(r'\d+') or { panic(err) }
	assert re.replace_by_fn('abc', widen_repl) == 'abc'
	assert re.replace_by_fn('', widen_repl) == ''
}

// `replace` on an empty input never enters the loop, so the result is empty.
fn test_replace_on_an_empty_input() {
	re := regex.regex_opt(r'\d+') or { panic(err) }
	assert re.replace('', '#') == ''
}

// `replace` takes a shared receiver and clones the mutable state, so a
// constant compiled regex can be reused across calls without the second call
// seeing the first one's group data.
const shared_digits = regex.regex_opt(r'(\d+)')!

fn test_replace_on_a_const_regex_is_repeatable() {
	assert shared_digits.replace('abc 123 def', r'[\0]') == 'abc [123] def'
	assert shared_digits.replace('abc 123 def', r'[\0]') == 'abc [123] def'
	assert shared_digits.groups.len == 0
	assert shared_digits.replace('4 5 6', r'[\0]') == '[4] [5] [6]'
}

fn test_zero_width_split_does_not_invent_boundary_sections() {
	for pattern in ['', r'a{0}', r'()', r'(?:)'] {
		mut re := regex.regex_opt(pattern) or { panic(err) }
		assert re.split('a') == ['a'], pattern
		assert re.split('ab') == ['a', 'b'], pattern
		assert re.split('') == [''], pattern
	}
}

const replace_re = regex.regex_opt(r'(\d+)')!

fn test_replace_on_const_regex() {
	assert replace_re.replace('abc 123 def', r'[\0]') == 'abc [123] def'
	assert replace_re.groups.len == 0
}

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
