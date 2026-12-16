import regex

// One row of the character-class tables: a fully anchored pattern, the text it
// runs against, and whether it should match.
struct ClassCase {
	pattern string
	text    string
	matches bool
}

const metachar_cases = [
	ClassCase{r'^\d+$', '123', true},
	ClassCase{r'^\d+$', '12a', false},
	ClassCase{r'^\d+$', '', false},
	ClassCase{r'^\D+$', 'abc', true},
	ClassCase{r'^\D+$', 'a1', false},
	ClassCase{r'^\w+$', 'a_1', true},
	ClassCase{r'^\w+$', 'a-1', false},
	ClassCase{r'^\W+$', '!@#', true},
	ClassCase{r'^\W+$', 'a!', false},
	ClassCase{r'^\s+$', ' \t\n', true},
	ClassCase{r'^\s+$', ' a', false},
	ClassCase{r'^\S+$', 'abc', true},
	ClassCase{r'^\S+$', 'a b', false},
	ClassCase{r'^\a+$', 'abc', true},
	ClassCase{r'^\a+$', 'aBc', false},
	ClassCase{r'^\A+$', 'ABC', true},
	ClassCase{r'^\A+$', 'aBC', false},
]

const class_body_cases = [
	ClassCase{r'^[abc]+$', 'abcabc', true},
	ClassCase{r'^[abc]+$', 'abd', false},
	ClassCase{r'^[a-z]+$', 'abc', true},
	ClassCase{r'^[a-z]+$', 'aB', false},
	ClassCase{r'^[a-zA-Z0-9]+$', 'aZ9', true},
	ClassCase{r'^[a-zA-Z0-9]+$', 'aZ9_', false},
	ClassCase{r'^[^0-9]+$', 'abc', true},
	ClassCase{r'^[^0-9]+$', 'a1', false},
	ClassCase{r'^[a-z-]+$', 'a-b', true},
	ClassCase{r'^[-a-z]+$', '-a', true},
	ClassCase{r'^[\d]+$', '123', true},
	ClassCase{r'^[\w]+$', 'a_1', true},
	ClassCase{r'^[\s]+$', ' ', true},
	ClassCase{r'^[\S]+$', 'a', true},
	ClassCase{r'^[^\d]+$', 'abc', true},
	ClassCase{r'^[^\d]+$', '1', false},
	ClassCase{r'^[^\s]+$', 'a', true},
	ClassCase{r'^[\w-]+$', 'a-b', true},
	ClassCase{r'^[a-z\-]+$', 'a-', true},
	ClassCase{r'^[a-z\-]+$', 'a_b', false},
]

const escaped_cases = [
	ClassCase{r'^\.+$', '..', true},
	ClassCase{r'^\.+$', 'ab', false},
	ClassCase{r'^\*+$', '**', true},
	ClassCase{r'^\++$', '++', true},
	ClassCase{r'^\?+$', '??', true},
	ClassCase{r'^\(+$', '((', true},
	ClassCase{r'^\)+$', '))', true},
	ClassCase{r'^\[+$', '[[', true},
	ClassCase{r'^\]+$', ']]', true},
	ClassCase{r'^\{+$', '{{', true},
	ClassCase{r'^\}+$', '}}', true},
	ClassCase{r'^\|+$', '||', true},
	ClassCase{r'^\^+$', '^^', true},
	ClassCase{r'^\!+$', '!!', true},
	ClassCase{r'^\:+$', '::', true},
	ClassCase{r'^\-+$', '--', true},
	ClassCase{r'^\\+$', '\\\\', true},
]

const unescaped_cases = [
	ClassCase{r'^.+$', '..', true},
	ClassCase{r'^a*b$', 'b', true},
]

fn check_class_cases(cases []ClassCase) {
	mut re := regex.RE{}
	for c in cases {
		if re.prog_len == 0 || re.query != c.pattern {
			re = regex.regex_opt(c.pattern) or { panic(err) }
		}
		assert re.matches_string(c.text) == c.matches, 'pattern "${c.pattern}" on "${c.text}": want ${c.matches}'
	}
}

fn test_metachars_match_their_character_sets() {
	check_class_cases(metachar_cases)
}

fn test_char_class_bodies_match_their_listed_characters() {
	check_class_cases(class_body_cases)
}

fn test_backslash_escapes_a_meta_character() {
	check_class_cases(escaped_cases)
}

fn test_unescaped_meta_characters_keep_their_special_meaning() {
	check_class_cases(unescaped_cases)
}

// A negated class steps over the newline, because the module has no "dotall"
// split: both `.` and `[^x]` match `\n`.
//
// NOTE: `\n`, `\t`, `\r`, `\v` and `\f` are not escapes in this engine. Outside
// a class they are `err_syntax_error`; inside one the backslash is dropped and
// only the letter remains, so `[^\n]` means "not the letter n" and happily
// matches the newline itself.
fn test_negated_char_class_matches_a_newline() {
	mut any := regex.regex_opt(r'[^a]') or { panic(err) }
	start, end := any.match_string('\n')
	assert start == 0 && end == 1

	mut run := regex.regex_opt(r'[^a]+') or { panic(err) }
	run_start, run_end := run.match_string('b\nb')
	assert run_start == 0 && run_end == 3

	mut not_letter_n := regex.regex_opt(r'[^\n]+') or { panic(err) }
	nn_start, nn_end := not_letter_n.match_string('ab\ncd')
	assert nn_start == 0 && nn_end == 5
}

fn test_newline_and_tab_escapes_are_not_supported() {
	for pattern in [r'\n', r'\t', r'\r', r'\v', r'\f', r'\0'] {
		_, re_err, _ := regex.regex_base(pattern)
		assert re_err == regex.err_syntax_error, 'pattern "${pattern}" gave ${re_err}'
	}
	// the class form keeps only the letter
	mut letter := regex.regex_opt(r'[\n]') or { panic(err) }
	assert letter.matches_string('n')
	assert !letter.matches_string('\n')
}

// `\s` is the fixed western set from the module constants, so a non-breaking
// space is not a space here.
fn test_space_metachar_is_the_ascii_space_set() {
	spaces := [' ', '\t', '\n', '\r', '\v', '\f']
	mut re := regex.regex_opt(r'^\s+$') or { panic(err) }
	for ch in spaces {
		assert re.matches_string(ch), 'expected "${ch.bytes()}" to be a space'
	}
	assert !re.matches_string('\u00a0')
	assert !re.matches_string('x')
}

fn test_char_class_ranges_cross_ascii_boundaries() {
	mut digits := regex.regex_opt(r'^[0-9]+$') or { panic(err) }
	assert digits.matches_string('0123456789')
	assert !digits.matches_string('0123456789a')

	mut alnum := regex.regex_opt(r'^[0-9a-fA-F]+$') or { panic(err) }
	assert alnum.matches_string('deadBEEF09')
	assert !alnum.matches_string('deadBEEF09g')

	mut punct := regex.regex_opt(r'^[!-/]+$') or { panic(err) }
	assert punct.matches_string('!"#$%&\'()*+,-./')
	assert !punct.matches_string('!"/a')
}

// NOTE: `\x`.. and `\X`.. escapes are only parsed as bytes outside a class.
// Inside one, the backslash is dropped and `x`, the digits and the `-` become
// literal class members, so `[\x41-\x43]` is the set `{x, 4, 1}` plus the
// range `1`..`\` and does match `ABCD` for reasons unrelated to hex.
fn test_hex_escapes_are_not_parsed_inside_a_char_class() {
	mut hex := regex.regex_opt(r'^[\x41]+$') or { panic(err) }
	assert !hex.matches_string('A')
	assert hex.matches_string('x41')

	mut hex_range := regex.regex_opt(r'^[\x41-\x43]+$') or { panic(err) }
	assert hex_range.matches_string('ABCD')
}

fn test_unterminated_char_class_is_a_syntax_error() {
	for pattern in [r'[]', r'[]]', r'[^]', r'[a', r'[abc', r'[\d'] {
		_, re_err, _ := regex.regex_base(pattern)
		assert re_err == regex.err_syntax_error, 'pattern "${pattern}" gave ${re_err}'
	}
}

fn test_char_class_literal_hyphens() {
	for pattern in ['^[a-z-]+$', '^[a-z0-9-]+$', '^[a-z0-9_-]+$', '^[-a-z]+$', r'^[a-z\-]+$']! {
		mut re := regex.regex_opt(pattern) or { panic(err) }
		for text in ['-', 'a-c', 'abc', '---']! {
			assert re.matches_string(text), '${pattern}: ${text}'
		}
		for text in ['', 'A', 'a+c']! {
			assert !re.matches_string(text), '${pattern}: ${text}'
		}
	}
	mut re := regex.regex_opt('^[-]+$') or { panic(err) }
	assert re.matches_string('-')
	assert re.matches_string('---')
	assert !re.matches_string('a')
	mut negated := regex.regex_opt('^[^a-z-]+$') or { panic(err) }
	assert negated.matches_string('123_')
	assert !negated.matches_string('-')
	assert !negated.matches_string('abc')
}

fn test_char_class_minus_after_range() {
	patterns := ['^[a-z-0-9]+$', '^[0-9-a-z]+$', '^[a-b-c-d]+$', '^[a-z-A-Z]+$']
	matching := [
		['abc', '123', 'abc123', 'abc-123', '-'],
		['123', 'abc', '123-abc'],
		['abcd', 'abcd-', 'a-b-c-d'],
		['abc', 'xyz', 'abc-xyz'],
	]
	not_matching := [
		['', 'A', '_', '!'],
		['', 'A', '_'],
		['', 'e', 'A'],
		['', '123', '_'],
	]
	for i, pattern in patterns {
		re := regex.regex_opt(pattern) or { panic(err) }
		for text in matching[i] {
			assert re.matches_string(text), '${pattern}: ${text}'
		}
		for text in not_matching[i] {
			assert !re.matches_string(text), '${pattern}: ${text}'
		}
	}
}

fn test_char_class_minus_after_range_with_uppercase_and_negation() {
	positive := regex.regex_opt('^[a-z-A-Z]+$') or { panic(err) }
	for text in ['AZ', 'az', 'a-Z', '-']! {
		assert positive.matches_string(text)
	}
	negative := regex.regex_opt('^[^a-z-0-9]+$') or { panic(err) }
	for text in ['A', '_', '!']! {
		assert negative.matches_string(text)
	}
	for text in ['a', 'z', '-', '0', '9', 'A-a']! {
		assert !negative.matches_string(text)
	}
}

fn test_char_class_minus_after_range_preserves_escapes_and_class_boundaries() {
	escaped := regex.regex_opt(r'^[a-z\-0-9]+$') or { panic(err) }
	assert escaped.matches_string('abc-123')
	assert !escaped.matches_string('A')
	separate := regex.regex_opt('^[a-z][-0-9]+$') or { panic(err) }
	assert separate.matches_string('a-7')
	assert separate.matches_string('z09')
	assert !separate.matches_string('aA')
	assert !separate.matches_string('a')
}

fn test_char_class_minus_after_unicode_range() {
	re := regex.regex_opt('^[α-γ-0-9]+$') or { panic(err) }
	for text in ['αβγ', 'α-12', '-']! {
		assert re.matches_string(text)
	}
	for text in ['δ', 'A', '_']! {
		assert !re.matches_string(text)
	}
}

fn test_or_with_multiple_character_group_tokens() {
	mut re := regex.regex_opt('^((cat)|(dog))$') or { panic(err) }
	assert re.matches_string('cat')
	assert re.matches_string('dog')
	assert !re.matches_string('catdog')
	assert !re.matches_string('cow')
}

// One row of the flag tables: the pattern, the text, and the (start, end)
// pair, all run with the named flag set.
struct FlagCase {
	pattern string
	text    string
	start   int
	end     int
}

// One row of the case folding table: the same fields plus the start index the
// pattern reports *without* the flag, so the flag is proven to be what changed
// the answer.
struct CaseFoldCase {
	pattern     string
	text        string
	start       int
	end         int
	plain_start int
}

// `f_nl` stops the match at the first newline, which the default (stop at end
// of string) does not.
const new_line_flag_cases = [
	FlagCase{r'a.c', 'a\nc', -1, 1},
	FlagCase{r'\w+', 'ab\ncd', 0, 2},
	FlagCase{r'\w+', '\nab', -1, 0},
	FlagCase{r'abc', 'abc', 0, 3},
]

// `f_bin` ignores the utf-8 decoding, so a multibyte character is no longer a
// single token.
const binary_flag_cases = [
	FlagCase{'é', 'é', 0, 2},
	FlagCase{'aé', 'aé', 0, 3},
]

// `f_efm` returns as soon as the first token of the query matches.
const first_match_flag_cases = [
	FlagCase{r'abc', 'abc', 1, 2},
	FlagCase{r'\d+', '123', 1, 2},
]

// `f_ci` folds ASCII case on simple chars, on char classes and on the
// backslash validators alike.
const case_insensitive_cases = [
	CaseFoldCase{
		pattern:     r'hello'
		text:        'HeLLo'
		start:       0
		end:         5
		plain_start: -1
	},
	CaseFoldCase{
		pattern:     r'^[A-Z]+$'
		text:        'abcXYZ'
		start:       0
		end:         6
		plain_start: -1
	},
	CaseFoldCase{
		pattern:     r'^\a+$'
		text:        'AbC'
		start:       0
		end:         3
		plain_start: -1
	},
	CaseFoldCase{
		pattern:     r'^[a-f]+$'
		text:        'ABCdef'
		start:       0
		end:         6
		plain_start: -1
	},
	CaseFoldCase{
		pattern:     r'^[^a]+$'
		text:        'B'
		start:       0
		end:         1
		plain_start: 0
	},
]

fn test_dot_matches_a_newline_because_there_is_no_dotall_flag() {
	mut re := regex.regex_opt(r'a.c') or { panic(err) }
	start, end := re.match_string('a\nc')
	assert start == 0 && end == 3

	// the same, through a group and a star
	mut star := regex.regex_opt(r'^a(.*)b$') or { panic(err) }
	star_start, star_end := star.match_string('a\nb')
	assert star_start == 0 && star_end == 3
}

fn test_consecutive_dots_are_a_syntax_error() {
	for pattern in [r'..', r'a..b', r'...', r'.{2}.', r'.*.', r'.?.'] {
		_, re_err, _ := regex.regex_base(pattern)
		assert re_err == regex.err_consecutive_dots, 'pattern "${pattern}" gave ${re_err}'
	}
}

fn test_new_line_flag_stops_the_match_at_a_newline() {
	for c in new_line_flag_cases {
		mut re := regex.regex_opt(c.pattern) or { panic(err) }
		re.flag |= regex.f_nl
		start, end := re.match_string(c.text)
		msg := 'pattern "${c.pattern}" on "${c.text}" with f_nl'
		assert start == c.start, '${msg}: start ${start}, want ${c.start}'
		assert end == c.end, '${msg}: end ${end}, want ${c.end}'
	}

	// the same cases without the flag run on to the end of the string
	mut plain := regex.regex_opt(r'a.c') or { panic(err) }
	plain_start, plain_end := plain.match_string('a\nc')
	assert plain_start == 0 && plain_end == 3
}

fn test_binary_flag_treats_a_multibyte_char_as_bytes() {
	for c in binary_flag_cases {
		mut utf8 := regex.regex_opt(c.pattern) or { panic(err) }
		utf8_start, utf8_end := utf8.match_string(c.text)
		assert utf8_start == c.start, 'utf8 pattern "${c.pattern}" on "${c.text}"'
		assert utf8_end == c.end, 'utf8 pattern "${c.pattern}" on "${c.text}"'
	}
	mut bin := regex.regex_opt('é') or { panic(err) }
	bin.flag |= regex.f_bin
	bin_start, bin_end := bin.match_string('é')
	assert bin_start == regex.no_match_found, 'got start ${bin_start}'
	assert bin_end == 0
}

fn test_first_match_flag_exits_on_the_first_token() {
	for c in first_match_flag_cases {
		mut re := regex.regex_opt(c.pattern) or { panic(err) }
		re.flag |= regex.f_efm
		start, end := re.match_string(c.text)
		msg := 'pattern "${c.pattern}" on "${c.text}" with f_efm'
		assert start == c.start, '${msg}: start ${start}, want ${c.start}'
		assert end == c.end, '${msg}: end ${end}, want ${c.end}'
	}
}

fn test_case_insensitive_flag_folds_ascii_case() {
	for c in case_insensitive_cases {
		mut re := regex.regex_opt(c.pattern) or { panic(err) }
		re.flag |= regex.f_ci
		start, end := re.match_string(c.text)
		msg := 'pattern "${c.pattern}" on "${c.text}" with f_ci'
		assert start == c.start, '${msg}: start ${start}, want ${c.start}'
		assert end == c.end, '${msg}: end ${end}, want ${c.end}'

		mut plain := regex.regex_opt(c.pattern) or { panic(err) }
		plain_start, _ := plain.match_string(c.text)
		assert plain_start == c.plain_start, '${msg}: without the flag the start was ${plain_start}, want ${c.plain_start}'
	}
}

// A case folded pattern must accept the lower and the upper spelling of the
// same word, which is what matching the lowercased pattern by hand gives.
fn test_case_insensitive_matching_equals_the_lowercased_pattern() {
	words := ['Hello', 'WORLD', 'MiXeD', 'abc', 'ABC', 'xYz', 'AaBbCc']
	for word in words {
		mut folded := regex.regex_opt(word) or { panic(err) }
		folded.flag |= regex.f_ci
		lower := word.to_lower()
		upper := word.to_upper()
		mut lowered := regex.regex_opt(lower) or { panic(err) }
		mut uppered := regex.regex_opt(upper) or { panic(err) }
		assert folded.matches_string(lower) == lowered.matches_string(lower), 'word "${word}": folded and lowercased disagree on the lower spelling'
		assert folded.matches_string(upper) == uppered.matches_string(upper), 'word "${word}": folded and uppercased disagree on the upper spelling'
	}
}

// The backslash validators are ASCII only, so a non ASCII letter is not a
// word char here even though the dot matches it as one token.
fn test_word_chars_are_ascii_only() {
	mut re := regex.regex_opt(r'\w+') or { panic(err) }
	start, end := re.match_string('héllo wörld')
	assert start == 0 && end == 1

	mut cls := regex.regex_opt(r'[a-z]+') or { panic(err) }
	cls_start, cls_end := cls.match_string('café')
	assert cls_start == 0 && cls_end == 3

	mut dot := regex.regex_opt(r'.+') or { panic(err) }
	dot_start, dot_end := dot.match_string('aé')
	assert dot_start == 0 && dot_end == 3
}

// A multibyte character is a single token: the pattern advances by its full
// byte length, and a `find` reports byte offsets.
fn test_a_multibyte_char_is_one_token() {
	mut re := regex.regex_opt('é') or { panic(err) }
	start, end := re.find('xéy')
	assert start == 1 && end == 3

	mut cls := regex.regex_opt('[é]') or { panic(err) }
	cls_start, cls_end := cls.find('xéy')
	assert cls_start == 1 && cls_end == 3

	mut range := regex.regex_opt('[à-ÿ]+') or { panic(err) }
	r_start, r_end := range.match_string('àáâ abc')
	assert r_start == 0 && r_end == 6
}

// `get_query` rebuilds the query from the compiled program. It is idempotent:
// compiling its output gives the same program back.
fn test_get_query_round_trips() {
	patterns := [r'abc', r'a+b*c?', r'a{2,4}?', r'[a-z]+', r'^a$', r'(a)(?:b)(?!c)', r'\d\w\s',
		r'a|b|c', r'[^x]', r'.', r'\x41', r'(?P<n>ab)+', r'[a-z\-]+']
	for pattern in patterns {
		mut first := regex.regex_opt(pattern) or { panic(err) }
		query := first.get_query()
		mut second := regex.regex_opt(query) or {
			assert false, 'pattern "${pattern}": rebuilt query "${query}" does not compile'
			continue
		}
		assert second.get_query() == query, 'pattern "${pattern}": rebuilt query "${query}" is not stable'
	}
}

// `get_code` dumps the compiled program: one line per token, ending in a
// PROG_END instruction.
fn test_get_code_dumps_the_compiled_program() {
	mut re := regex.regex_opt(r'a+b') or { panic(err) }
	code := re.get_code()
	assert code.contains('v RegEx compiler v ${regex.v_regex_version} output:')
	assert code.contains('ist: 7fffffff [a]      query_ch {  1,MAX}')
	assert code.contains('ist: 7fffffff [b]      query_ch {  1,  1}')
	assert code.contains('ist: 88000000 PROG_END {  0,  0}')
	assert code.ends_with('========================================\n')
}

// With `debug` set, `get_query` prefixes each capturing group with its id and
// marks a non capturing one with `#-1`.
fn test_get_query_prints_group_ids_when_debugging() {
	mut re := regex.regex_opt(r'(a)(?:b)') or { panic(err) }
	assert re.get_query() == '(a)(?:b)'
	re.debug = 1
	assert re.get_query() == '#0(a)#-1(?:b)'
	re.debug = 0
	assert re.get_query() == '(a)(?:b)'
}

fn test_anchor_start() {
	mut re := regex.regex_opt(r'^\w+') or { panic(err) }
	start, end := re.find('id.')
	assert start == 0
	assert end == 2
}

fn test_anchor_end() {
	mut re := regex.regex_opt(r'\w+$') or { panic(err) }
	start, end := re.find('(id')
	assert start == 1
	assert end == 3
}

fn test_anchor_both() {
	mut re := regex.regex_opt(r'^\w+$') or { panic(err) }
	start, end := re.find('(id)')
	assert start == -1
	assert end == -1
}

fn test_anchor_both_find_multiline() {
	text := 'TITLE\n\nThis is a test.'
	mut re := regex.regex_opt(r'^\w+$') or { panic(err) }
	start, end := re.find(text)
	assert start == 0
	assert end == 5
}

fn test_anchor_both_find_all_multiline() {
	text := 'TITLE\n\nThis is a test.'
	mut re := regex.regex_opt(r'^\w+$') or { panic(err) }
	res := re.find_all(text)
	assert res == [0, 5]
}

fn test_anchor_both_find_all_str_multiline() {
	text := 'TITLE\n\nThis is a test.'
	mut re := regex.regex_opt(r'^\w+$') or { panic(err) }
	res := re.find_all_str(text)
	assert res == ['TITLE']
}

fn bounds_replacement(_ regex.RE, text string, start int, end int) string {
	assert start >= 0 && end <= text.len
	return '#'
}

fn test_non_word_classes_do_not_match_the_end_of_the_subject() {
	for pattern in [r'\W', r'\D', r'\S', r'[^a-z]', r'.'] {
		mut re := regex.regex_opt(pattern) or { panic(err) }
		start, end := re.match_string('')
		assert start == -1 && end == 0, pattern
		assert re.find_all('') == []int{}, pattern
		assert re.find_all_str('') == []string{}, pattern
	}
	mut re := regex.regex_opt(r'\W') or { panic(err) }
	for text in ['', 'z', 'zz']! {
		start, end := re.find(text)
		assert start == -1 && end == -1
		from_start, from_end := re.find_from(text, text.len)
		assert from_start == -1 && from_end == -1
		assert re.find_all(text) == []int{}
		assert re.find_all_str(text) == []string{}
		assert re.split(text) == [text]
		assert re.replace(text, '#') == text
		assert re.replace_simple(text, '#') == text
		assert re.replace_n(text, '#', 1) == text
		assert re.replace_by_fn(text, bounds_replacement) == text
	}
}

fn test_consuming_tokens_stop_at_the_subject_boundary() {
	for pattern in [r'.+', r'\W+', r'[^a-z]+'] {
		mut re := regex.regex_opt(pattern) or { panic(err) }
		start, end := re.find('!!')
		assert start == 0 && end == 2, pattern
		assert re.find_all('!!') == [0, 2], pattern
		assert re.find_all_str('!!') == ['!!'], pattern
	}
	mut required := regex.regex_opt(r'a\W') or { panic(err) }
	start, _ := required.match_string('a')
	assert start == -1
	mut optional := regex.regex_opt(r'a\W?') or { panic(err) }
	opt_start, opt_end := optional.match_string('a')
	assert opt_start == 0 && opt_end == 1
	mut empty := regex.regex_opt(r'a*') or { panic(err) }
	assert empty.find_all('b') == [0, 0, 1, 1]
}

fn test_match_base_uses_the_explicit_length_without_a_terminator() {
	bytes := [u8(`a`), `!`]
	mut re := regex.regex_opt(r'a\W') or { panic(err) }
	start, _ := re.match_base(bytes.data, 1)
	assert start == -1
	full_start, full_end := re.match_base(bytes.data, bytes.len)
	assert full_start == 0 && full_end == 2
	mut any := regex.regex_opt(r'.') or { panic(err) }
	// A truncated multibyte sequence must not read the following bytes.
	utf8_bytes := [u8(0xe2), 0x82, 0xac]
	utf8_start, utf8_end := any.match_base(utf8_bytes.data, 1)
	assert utf8_start == 0 && utf8_end == 1
}

fn test_nul_bytes_inside_the_subject_are_still_matchable() {
	mut re := regex.regex_opt(r'\W') or { panic(err) }
	text := '\x00'
	start, end := re.match_string(text)
	assert start == 0 && end == 1
	assert re.find_all(text) == [0, 1]
	mut any := regex.regex_opt(r'.') or { panic(err) }
	empty_start, empty_end := any.match_base(unsafe { nil }, 0)
	assert empty_start == -1 && empty_end == 0
}

fn test_boundary_keeps_the_final_real_character_for_a_required_token() {
	for pattern in [r'^a+.$', r'^a+a$', r'^[a]+.$', r'^\w+.$', r'^([^a-z]+.)$'] {
		text := if pattern == r'^([^a-z]+.)$' { '!!!' } else { 'aaa' }
		mut re := regex.regex_opt(pattern)!
		start, end := re.match_string(text)
		assert start == 0 && end == text.len, '${pattern}: ${start}, ${end}'
	}
	mut unicode_re := regex.regex_opt(r'^é+.$')!
	start, end := unicode_re.match_string('ééé')
	assert start == 0 && end == 'ééé'.len
}

fn test_exit_on_first_match_respects_the_exact_buffer_length() {
	bytes := [u8(`a`)]
	mut re := regex.regex_opt('a')!
	re.flag |= regex.f_efm
	start, end := re.match_base(bytes.data, bytes.len)
	assert start == 1 && end == 1
}

fn test_complex_matching001() {
	tmp_text := r"@[export:'something']
const (
some_const   = [1114111, 127, 2047, 65535, 1114111]!

)

@[export:'something_empty']
const (
empty_const   = ()
)
"
	query := r'\[export:\S+\]\sconst\s\(\s+\S+\s{3}=\s\('
	mut re := regex.regex_opt(query) or { panic(err) }
	mut a := re.find_all(tmp_text)
	assert a == [88, 140]
}

fn test_complex_matching002() {
	text := '<?xml version="1.0" encoding="utf-8"?>
<resources>
    <string name="v_app_name">V0</string>
    <!-- comment -->
    <string name="v_lib_name">v1</string>
    <string name="v_lib_name2">v2</string>
</resources>
'

	mut re := regex.regex_opt(r'.*<resources>.+<string name="v_lib_name">([^<]+)') or { panic(err) }

	start, _ := re.match_string(text)
	if start >= 0 && re.groups.len > 0 {
		// check that we have obtained our 'v1' value
		assert text#[re.groups[0]..re.groups[1]] == 'v1'
		return
	}
	assert false
}

fn test_complex_matching003() {
	text := 'abcdefgt1234abcd<tag name="mio_tag">value</tag>'

	mut re := regex.regex_opt(r'\w*<tag\s*name\s*="mio_tag">([^<]+)') or { panic(err) }

	start, end := re.match_string(text)
	if start >= 0 && re.groups.len > 0 {
		println('found ${text#[start..end]}')
		println('group: ${text#[re.groups[0]..re.groups[1]]}')
		return
	}
	assert false
}
