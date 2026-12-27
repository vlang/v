import regex

// Extra tests for the regex engine, kept in their own file so the tables in
// `regex_test.v` stay untouched.

fn extra_regex(pattern string) regex.RE {
	return regex.regex_opt(pattern) or { panic('pattern "${pattern}": ${err}') }
}

// Each pattern is rejected by a different parser stage: a hex escape with a
// non hex digit, a multibyte character inside `{m,n}`, a group name with an
// invalid character, a group name that never closes, and two adjacent
// alternation operators.
struct PatternError {
	pattern string
	want    int
}

fn test_malformed_patterns_report_the_parser_error() {
	cases := [
		PatternError{r'\xZZ', regex.err_syntax_error},
		PatternError{r'a{é}', regex.err_syntax_error},
		PatternError{r'(?P<a-b>x)', regex.err_group_qm_notation},
		PatternError{r'(?P<abc', regex.err_group_qm_notation},
		PatternError{r'a||b', regex.err_syntax_error},
	]
	for c in cases {
		_, re_err, _ := regex.regex_base(c.pattern)
		assert re_err == c.want, 'pattern "${c.pattern}": regex_base gave ${re_err}, want ${c.want}'

		mut re := regex.new()
		re.compile_opt(c.pattern) or {
			assert err.code() == c.want, 'pattern "${c.pattern}": regex_opt gave ${err.code()}, want ${c.want}'
			continue
		}
		assert false, 'pattern "${c.pattern}" unexpectedly compiled'
	}
}

// A zero width group between two dot tokens is skipped while the compiler
// looks for consecutive dots, so the second dot is still rejected.
fn test_dot_after_a_zero_width_group_is_rejected() {
	_, re_err, _ := regex.regex_base(r'.(a){0}.')
	assert re_err == regex.err_syntax_error
}

// The OR jump over a group lands after the group end. A zero repeat group
// between the OR and the next one is skipped while that target is computed.
fn test_alternation_jumps_over_groups() {
	mut re := extra_regex(r'a|(b)')
	assert re.matches_string('a')
	assert re.matches_string('b')

	mut zero := extra_regex(r'a|(b){0}(c)')
	assert zero.matches_string('c')
}

// get_code prints one line per compiled token. Every token kind and the
// debug only parts of a line (the `last!` marker, OR jump targets, the greedy
// `?`) are checked here.
fn test_get_code_dumps_every_token_kind() {
	cases := [
		[r'a\d', r'[\d]     BSLS last!'],
		[r'a[a-z]', 'CHAR_CLASS_POS last!'],
		[r'a[^x]', 'CHAR_CLASS_NEG last!'],
		[r'a.', 'DOT_CHAR'],
		[r'a\x41', '[0x41]HEXquery_ch'],
		[r'a{2,}', '{  2,MAX}'],
		[r'a{2,4}?', '{  2,  4}?'],
		[r'(?P<n>a)', 'GROUP_START #:0 ?P<n>'],
		[r'(?:a)', 'GROUP_START #:-1 ?:'],
		[r'(a)', 'GROUP_END   #:0'],
		[r'a|b', 'if false go:'],
	]
	for c in cases {
		re := extra_regex(c[0])
		code := re.get_code()
		assert code.contains(c[1]), 'pattern "${c[0]}": "${c[1]}" not found in\n${code}'
	}
}

// get_query rebuilds the source from the program: a `{min,MAX}` range is
// printed as such, and the OR jump targets only appear while debugging.
fn test_get_query_rebuilds_range_and_alternation_tokens() {
	mut ranged := extra_regex(r'a{2,}')
	assert ranged.get_query() == 'a{2,MAX}'

	mut or_re := extra_regex(r'a|b')
	assert or_re.get_query() == 'a|b'
	or_re.debug = 1
	assert or_re.get_query().contains('|{')
}

// `group_csave_flag` records captures as [group_id, start, end] triples behind
// a counter. The repeated group of `(a.*)+c` backtracks from the end of the
// text to [0, 2]; the saved list keeps one record with those final bounds.
fn test_group_continuous_save_keeps_the_last_capture_bounds() {
	mut re := extra_regex(r'(a.*)+c')
	re.group_csave_flag = true
	start, end := re.match_string('axc')
	assert start == 0
	assert end == 3
	assert re.group_csave == [1, 0, 0, 2]
}

fn check_match_debug_line(txt string) {
	assert txt.starts_with('flags: ') || txt.starts_with('# '), 'unexpected debug line: ${txt}'
}

struct DebugLineCounter {
mut:
	lines int
}

// With `debug` set, the matcher logs a flags header and one `#` line per FSM
// state. Level 2 logs every state, level 1 only the executed instructions.
// The second pattern mixes every printable token kind and fails at the end of
// the input, so the end of text state is logged too.
fn test_debug_logging_reports_the_matching_states() {
	mut counter := &DebugLineCounter{}
	mut re := extra_regex(r'(a|b)+c')
	re.log_func = fn [mut counter] (txt string) {
		check_match_debug_line(txt)
		counter.lines++
	}
	re.debug = 2
	start, end := re.match_string('abc')
	assert start == 0
	assert end == 3
	assert counter.lines > 0

	counter.lines = 0
	re.debug = 1
	re.match_string('abc')
	assert counter.lines > 0

	mut mixed := extra_regex(r'(a|b)+[c-f].\d{1,2}?x')
	mixed.log_func = fn [mut counter] (txt string) {
		check_match_debug_line(txt)
		counter.lines++
	}
	counter.lines = 0
	mixed.debug = 2
	miss_start, _ := mixed.match_string('abc5y')
	assert miss_start == regex.no_match_found
	assert counter.lines > 0
	mixed.debug = 0
	re.debug = 0
}

// A compile with `debug` set dumps the generated program through `log_func`.
fn test_debug_compile_logs_the_generated_program() {
	mut counter := &DebugLineCounter{}
	mut re := regex.new()
	re.log_func = fn [mut counter] (txt string) {
		assert txt.contains('RegEx compiler v')
		assert txt.contains('PC:')
		counter.lines++
	}
	re.debug = 1
	re.compile_opt(r'a+(b|c)') or { panic(err) }
	assert counter.lines == 1
}

// `^` and `$` reject a match found at the wrong offset: a start anchored scan
// stops at the first rejected match, an end anchored one keeps advancing.
fn test_anchor_scanning_stops_or_advances() {
	mut start_anchor := extra_regex(r'^a')
	start, end := start_anchor.find_from('ba', 1)
	assert start == -1
	assert end == -1

	mut end_anchor := extra_regex(r'a$')
	e_start, e_end := end_anchor.find('ab')
	assert e_start == -1
	assert e_end == -1
	f_start, f_end := end_anchor.find_from('ab', 0)
	assert f_start == -1
	assert f_end == -1
	assert end_anchor.find_all('ab') == []int{}
	assert end_anchor.find_all_str('ab') == []string{}
}

// The new line flag ends a match at the first new line, and the groups that
// are still open at that point are closed and saved with the reached offset.
fn test_new_line_flag_closes_open_groups() {
	mut re := extra_regex(r'(a+)')
	re.flag |= regex.f_nl
	start, end := re.match_string('aa\nbb')
	assert start == 0
	assert end == 2
	assert re.groups == [int(0), 2]

	mut required := extra_regex(r'(a+)b')
	required.flag |= regex.f_nl
	miss_start, _ := required.match_string('aa\nbb')
	assert miss_start == regex.no_match_found
}

// A bounded greedy quantifier runs to its maximum and then gives repetitions
// back when the rest of the pattern needs the input.
fn test_bounded_greedy_quantifiers_give_back_repetitions() {
	mut dot := extra_regex(r'.{1,2}a')
	start, end := dot.match_string('aab')
	assert start == 0
	assert end == 2

	mut class := extra_regex(r'[a-z]{1,2}c')
	c_start, c_end := class.match_string('abc')
	assert c_start == 0
	assert c_end == 3

	mut bsls := extra_regex(r'\w{1,2}c')
	b_start, b_end := bsls.match_string('abc')
	assert b_start == 0
	assert b_end == 3
}

// A repeated group that never reaches its minimum reports no match instead
// of looping, for plain and nested groups.
fn test_repeated_group_without_a_final_match() {
	for pattern in [r'(a)+b', r'((a))+b', r'(a|b)*c'] {
		mut re := extra_regex(pattern)
		start, _ := re.match_string('aa')
		assert start == regex.no_match_found, pattern
	}
}

fn test_escaped_dollar_matches_literal() ! {
	mut price := regex.regex_opt(r'^\d+\$')!
	assert price.matches_string(r'15$')
	assert !price.matches_string('15')
	mut literal := regex.regex_opt(r'\$5')!
	assert literal.matches_string(r'$5')
	mut anchored := regex.regex_opt(r'\$$')!
	assert anchored.find_all_str(r'$x$') == [r'$']
}

fn test_recompile_clears_pattern_anchors_but_keeps_caller_flags() ! {
	mut re := regex.new()
	re.compile_opt(r'^a$')!
	re.compile_opt('b')!
	start, end := re.find('abc')
	assert start == 1 && end == 2
	re.flag = regex.f_ms | regex.f_ci
	re.compile_opt(r'^a$')!
	re.compile_opt('b')!
	assert re.flag == regex.f_ms | regex.f_ci
	assert re.matches_string('B')
}

fn test_recompile_resets_captures_and_token_state() ! {
	mut re := regex.new()
	re.compile_opt(r'(?P<old>[a])')!
	assert re.matches_string('a')
	re.compile_opt(r'(?P<new>[b])([c])')!
	assert 'old' !in re.group_map
	assert re.matches_string('bc')
	assert re.get_group_by_name('bc', 'new') == 'b'
	assert re.get_group_by_id('bc', 1) == 'c'
	re.compile_opt('x')!
	assert re.groups.len == 0
	assert re.group_map.len == 0
	assert re.matches_string('x')
}

fn test_unbalanced_nested_groups_report_compile_errors() {
	for pattern in ['((a', '(((a', '('] {
		if _ := regex.regex_opt(pattern) {
			assert false, 'accepted ${pattern}'
		} else {
			assert err.code() == regex.err_group_not_balanced
		}
		_, code, _ := regex.regex_base(pattern)
		assert code == regex.err_group_not_balanced
	}
}

fn test_recompile_grows_pattern_storage() ! {
	mut re := regex.new()
	long := 'a'.repeat(300)
	re.compile_opt(long)!
	assert re.matches_string(long)
	re.compile_opt('[ab]'.repeat(140))!
	assert re.matches_string('b'.repeat(140))
	mut short := regex.regex_opt('x')!
	short.compile_opt('((ab))')!
	assert short.matches_string('ab')
}

fn test_recompile_after_error_preserves_custom_nesting_limit() ! {
	mut re := regex.new()
	re.group_max_nested = 1
	if _ := re.compile_opt('^(?P<old>(ab))' + 'x'.repeat(300)) {
		assert false
	} else {
		assert err.code() == regex.err_groups_max_nested
	}
	re.compile_opt('(b)')!
	assert re.group_map.len == 0
	start, end := re.find('abc')
	assert start == 1 && end == 2
}

fn test_custom_group_count_survives_multiple_growths() ! {
	mut re := regex.new()
	re.group_max = 150
	re.compile_opt('x'.repeat(300))!
	if _ := re.compile_opt('(x)'.repeat(151)) {
		assert false
	} else {
		assert err.code() == regex.err_groups_overflow
	}
	assert re.group_max == 150
}

fn test_custom_nesting_limit_survives_multiple_growths() ! {
	mut re := regex.new()
	re.group_max_nested = 150
	re.compile_opt('x'.repeat(300))!
	if _ := re.compile_opt('('.repeat(151) + 'x' + ')'.repeat(151)) {
		assert false
	} else {
		assert err.code() == regex.err_groups_max_nested
	}
	assert re.group_max_nested == 150
}

fn test_default_group_limits_grow_repeatedly() ! {
	mut re := regex.new()
	re.compile_opt('x'.repeat(300))!
	re.compile_opt('('.repeat(151) + 'x' + ')'.repeat(151))!
	assert re.group_count == 151
}

fn test_named_groups_require_brackets_and_a_name() {
	for pattern in [r'(?P<>abc)', r'(?Pabc)'] {
		regex.regex_opt(pattern) or {
			assert err.code() == regex.err_group_qm_notation
			continue
		}
		assert false, '${pattern} unexpectedly compiled'
	}
	mut re := extra_regex(r'(?P<n>abc)')
	assert re.matches_string('abc')
	assert re.get_group_by_name('abc', 'n') == 'abc'
}

fn test_leading_closing_bracket_requires_an_escape() {
	for pattern in [r'[^]a]', r'[]a]'] {
		regex.regex_opt(pattern) or {
			assert err.code() == regex.err_syntax_error
			continue
		}
		assert false, '${pattern} unexpectedly compiled'
	}
	mut positive := extra_regex(r'[\]a]')
	assert positive.matches_string(']')
	assert positive.matches_string('a')
	mut negative := extra_regex(r'[^\]a]')
	assert !negative.matches_string(']')
	assert !negative.matches_string('a')
	assert negative.matches_string('b')
}
