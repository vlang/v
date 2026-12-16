import regex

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
