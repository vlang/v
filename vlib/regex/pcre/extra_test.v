import regex.pcre

// Extra tests for the pcre style engine, kept apart from the main driven
// `regex_test.v` so the existing tests stay untouched.

// The non whitespace metachar builds the inverted whitespace class.
fn test_non_whitespace_metachar() {
	re := pcre.compile(r'\S+') or { panic(err) }
	m := re.find('  ab ') or { panic('no match') }
	assert m.text == 'ab'
}

// Case insensitive bracket ranges expand both ways: an uppercase range also
// matches the lowercase spelling.
fn test_case_insensitive_uppercase_range() {
	re := pcre.compile(r'(?i)[A-Z]+') or { panic(err) }
	m := re.find('abcXYZ') or { panic('no match') }
	assert m.text == 'abcXYZ'
}

// In multiline mode a failing `$` assertion backtracks instead of failing the
// whole search, so `a$` can still match at the very end of the text.
fn test_multiline_end_anchor_backtracks() {
	re := pcre.compile(r'(?m)a$') or { panic(err) }
	if _ := re.find('ab') {
		assert false, 'a$ matched ab'
	}
	if _ := re.fullmatch('a') {
	} else {
		assert false, 'a$ did not match a'
	}
}

// Case folding also applies on the UTF-8 path of a single character.
fn test_ignore_case_with_a_utf8_literal() {
	re := pcre.compile(r'(?i)é') or { panic(err) }
	m := re.find('café') or { panic('no match') }
	assert m.text == 'é'
}

// A multibyte literal cannot match an invalid UTF-8 byte: decoding fails and
// the VM backtracks instead of comparing a zero length rune.
fn test_multibyte_literal_does_not_match_invalid_utf8() {
	bad := [u8(0x80), u8(0x41)].bytestr()
	re := pcre.compile(r'é') or { panic(err) }
	if _ := re.find(bad) {
		assert false, 'é matched invalid utf-8'
	}
}

// find_all advances byte by byte between matches and never starts a match on
// a UTF-8 continuation byte.
fn test_find_all_skips_utf8_continuation_bytes() {
	re := pcre.compile(r'a') or { panic(err) }
	matches := re.find_all('aé')
	assert matches.len == 1
	assert matches[0].text == 'a'
}

// Unbalanced parentheses are compile errors, like an unclosed `[` or `{`.
fn test_unbalanced_parentheses_are_rejected() {
	for pattern in ['(', '(a', '(?:a', '(?P<n>a', '(a|b', '((a)'] {
		if _ := pcre.compile(pattern) {
			assert false, '${pattern} was accepted'
		} else {
			assert err.msg() == 'Missing closing parenthesis', pattern
		}
	}
	for pattern in [')', 'a)', 'a)b', '(a))', 'a|b)'] {
		if _ := pcre.compile(pattern) {
			assert false, '${pattern} was accepted'
		} else {
			assert err.msg() == 'Unmatched closing parenthesis', pattern
		}
	}
	for pattern in ['(a)', '(?:a)', '(?P<n>a)', '\\(\\)', '[()]', '(?i)a'] {
		pcre.compile(pattern) or { assert false, '${pattern}: ${err}' }
	}
}

// Exhausting the backtracking stack is reported by the checked API instead of
// silently looking like a non match.
fn test_checked_api_reports_stack_overflow() {
	mut re := pcre.compile('^(a)*b$') or { panic(err) }
	re.max_stack_depth = 16
	if _, _ := re.find_checked('aaaaab') {
		assert false, 'expected a StackOverflowError'
	} else {
		assert err is pcre.StackOverflowError
		if err is pcre.StackOverflowError {
			assert err.max_stack_depth == 16
		}
	}
	// The legacy method keeps backtracking and returns no match.
	assert re.find('aaaaab') == none
	re.max_stack_depth = 64
	m, ok := re.find_checked('aaaaab') or { panic(err) }
	assert ok
	assert m.text == 'aaaaab'
}

// Checked matching aborts on overflow instead of exploring the alternate branch.
fn test_checked_api_does_not_fall_back_to_an_alternate_branch() {
	mut re := pcre.compile('^(a)*b|a') or { panic(err) }
	re.max_stack_depth = 16
	if _, _ := re.find_checked('aaaaab') {
		assert false, 'expected a StackOverflowError'
	} else {
		assert err is pcre.StackOverflowError
	}
	// Legacy behavior still explores the alternate branch.
	m := re.find('aaaaab') or { panic('no match') }
	assert m.text == 'a'
}

// A genuine non match is not an error, and the checked variants mirror the
// plain ones when the stack is large enough.
fn test_checked_api_non_match_and_find_all() {
	re := pcre.compile('z+') or { panic(err) }
	m, ok := re.find_checked('abc') or { panic(err) }
	assert !ok
	assert m.text == ''

	all := pcre.compile('a+') or { panic(err) }
	matches := all.find_all_checked('aa b aaa') or { panic(err) }
	assert matches.len == 2
	assert matches[0].text == 'aa'
	assert matches[1].text == 'aaa'

	fm_re := pcre.compile('abc') or { panic(err) }
	fm, fm_ok := fm_re.fullmatch_checked('abc') or { panic(err) }
	assert fm_ok
	assert fm.text == 'abc'
}
