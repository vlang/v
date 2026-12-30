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

fn test_reversed_char_class_range_is_rejected() {
	pcre.compile(r'[a-a]') or { panic(err) }
	for pattern in [r'[z-a]', r'[^z-a]', r'[9-0]', r'[β-α]', r'[\x62-\x61]'] {
		if _ := pcre.compile(pattern) {
			assert false, '${pattern} should be rejected'
		}
	}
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

// Exhausting max_stack_depth returns StackOverflowError on checked APIs rather
// than silently backtracking into a false negative or an incomplete branch.
fn test_stack_exhaustion_reports_error_on_checked_apis() ! {
	mut re := pcre.compile('^(a)*b$')!
	re.max_stack_depth = 16

	// Genuine non-match that fits in the stack returns (Match{}, false) with no error.
	_, no_match := re.find_checked('aac')!
	assert !no_match

	// Input that exceeds max_stack_depth fails closed with StackOverflowError.
	if _, _ := re.find_checked('aaaaab') {
		assert false, 'expected StackOverflowError from find_checked'
	} else {
		assert err is pcre.StackOverflowError
		if err is pcre.StackOverflowError {
			assert err.max_stack_depth == 16
		}
		assert err.msg().contains('max_stack_depth=16')
	}

	if _, _ := re.find_from_checked('aaaaab', 0) {
		assert false, 'expected StackOverflowError from find_from_checked'
	} else {
		assert err is pcre.StackOverflowError
	}

	if _, _ := re.fullmatch_checked('aaaaab') {
		assert false, 'expected StackOverflowError from fullmatch_checked'
	} else {
		assert err is pcre.StackOverflowError
	}

	if _ := re.find_all_checked('aaaaab') {
		assert false, 'expected StackOverflowError from find_all_checked'
	} else {
		assert err is pcre.StackOverflowError
	}

	// Raising max_stack_depth allows the same input to match cleanly.
	re.max_stack_depth = 64
	m, matched := re.find_checked('aaaaab')!
	assert matched
	assert m.text == 'aaaaab'
	fm, fmatched := re.fullmatch_checked('aaaaab')!
	assert fmatched
	assert fm.text == 'aaaaab'
	all := re.find_all_checked('aaaaab')!
	assert all.len == 1 && all[0].text == 'aaaaab'

	// Overflow inside a branch must fail closed on checked APIs rather than falling back to an alternate branch.
	mut alt := pcre.compile('^(a)*b|a')!
	alt.max_stack_depth = 16
	if _, _ := alt.find_checked('aaaaab') {
		assert false, 'expected StackOverflowError instead of silent fallback to alternate branch'
	} else {
		assert err is pcre.StackOverflowError
	}

	// Unchecked legacy APIs keep existing backtracking behavior for backward compatibility.
	legacy := pcre.compile('k(a)*b')!
	legacy_text := 'k' + 'a'.repeat(600) + 'c kab'
	legacy_match := legacy.find(legacy_text) or {
		assert false, 'expected legacy find to keep matching later occurrence'
		return
	}
	assert legacy_match.text == 'kab'
	if _, _ := legacy.find_checked(legacy_text) {
		assert false, 'expected find_checked to report StackOverflowError on the first attempt'
	} else {
		assert err is pcre.StackOverflowError
	}
}

fn test_dot_rejects_invalid_utf8_without_consuming_a_rune() ! {
	for input in [[u8(0xff)].bytestr(), [u8(0xc2)].bytestr()] {
		dot := pcre.compile(r'.')!
		assert dot.find(input) == none
		repeat := pcre.compile(r'.*')!
		m, matched := repeat.find_checked('abc' + input)!
		assert matched
		assert m.text == 'abc'
	}
}

fn test_long_greedy_single_rune_repeats() ! {
	text := 'a'.repeat(3000)
	for pattern in [r'.*', r'\w+', r'a*', r'[a-z]+'] {
		re := pcre.compile(pattern)!
		m := re.find(text) or { return error('no match for ${pattern}') }
		assert m.text.len == text.len
		checked, matched := re.fullmatch_checked(text)!
		assert matched
		assert checked.text == text
	}
	// The first failed rune ends the repeat and preserves earlier captures.
	mixed := 'aé猫😀'.repeat(750)
	re := pcre.compile(r'(prefix):.*')!
	m, matched := re.find_checked('prefix:' + mixed + '\nrest')!
	assert matched
	assert m.text == 'prefix:' + mixed
	assert m.groups == ['prefix']
	lazy := pcre.compile(r'.*?')!
	assert lazy.find(text)?.text == ''
}

fn test_rejects_malformed_brace_quantifiers() {
	for pattern in ['a{x}', 'a{}', 'a{2;3}', 'a{1,2,3}', 'a{,}', 'a{1,x}', 'a{1,-1}', 'a{+2}',
		'a{1_2}'] {
		if _ := pcre.compile(pattern) {
			assert false, '${pattern} was accepted'
		}
	}
	for pattern in ['a{0}', 'a{2}', 'a{,2}', 'a{2,}', 'a{2,3}?', r'a\{x\}'] {
		pcre.compile(pattern) or { assert false, '${pattern}: ${err}' }
	}
}

fn test_rejects_unsupported_group_syntax() {
	for pattern in ['a(?=b)', '(?!b)', '(?<=b)', '(?<!b)', '(?<n>a)', '(?>a)', '(?#note)', '(?i',
		'(?ix:a)'] {
		if _ := pcre.compile(pattern) {
			assert false, '${pattern} was accepted'
		}
	}
	for pattern in ['(?i)a', '(?im:a)', '(?:abc)', '(?P<n>abc)'] {
		pcre.compile(pattern) or { assert false, '${pattern}: ${err}' }
	}
}

fn test_nul_in_pattern_is_a_literal() ! {
	re := pcre.compile('abc\x00def')!
	assert re.fullmatch('abc\x00def') != none
	assert re.fullmatch('abc') == none
}

fn test_compile_rejects_invalid_pattern_encoding() {
	for pattern in ['abc\x80', 'abc\xc3', 'abc\xc3z', '(a\x80)'] {
		if _ := pcre.compile(pattern) {
			assert false, 'accepted invalid UTF-8'
		}
	}
}
