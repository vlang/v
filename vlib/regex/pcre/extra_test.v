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
