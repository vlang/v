/*
regex_test.v

Copyright (c) 2026 Dario Deledda. All rights reserved.
Use of this source code is governed by an MIT license
that can be found in the LICENSE file.
*/
import regex.pcre

fn main() {
	println('Running pcre tests...\n')

	test_regex()
	test_complex_quantifiers()
	test_range_quantifiers()
	test_anchors()
	test_word_boundaries()
	test_flags()
	test_named_groups()
	test_non_capturing_groups()

	// New features tests
	test_find_all()
	test_find_from()
	test_replace()
	// test_stress_vm()

	println('\nAll tests passed!')
}

// --- New Feature Tests ---

fn test_find_all() {
	println('\n--- Testing find_all() ---')

	// Basic extraction
	digits := compile_test_pattern(r'\d+')
	tst_find_all(digits, '123 abc 456', ['123', '456'])
	tst_find_all(compile_test_pattern(r'\w+'), 'hi there', ['hi', 'there'])

	// No matches
	tst_find_all(digits, 'no numbers', [])

	// Pattern matching empty strings (e.g., boundaries)
	// Note: Behavior depends on engine implementation regarding empty matches.
	// Current VM advances index if match length is 0 to avoid infinite loop.
	// Pattern \b matches at 0 (start), 3 (after 123), 4 (before abc), 7 (after abc)
	// But find_all usually returns non-overlapping text. \b returns empty string.
	// tst_find_all(compile_test_pattern(r'\b'), '123 abc', ['', '', '', '']) // Commented out, specific implementation detail

	// Anchored find_all (should only match once if anchored at start)
	tst_find_all(compile_test_pattern(r'^\w+'), 'word word word', ['word'])

	// Overlapping logic check (find_all is typically non-overlapping)
	// "ana" in "banana". Indices: 1 ("ana"). Next search starts at 4 ("na").
	tst_find_all(compile_test_pattern(r'ana'), 'banana', ['ana'])
}

fn test_find_from() {
	println('\n--- Testing find_from() ---')

	text := 'test test test'

	// Start from 0 (finds first)
	word := compile_test_pattern(r'test')
	tst_find_from(word, text, 0, 0, 'test')

	// Start from 1 (skips first, finds second)
	tst_find_from(word, text, 1, 5, 'test')

	// Start from 6 (finds third)
	tst_find_from(word, text, 6, 10, 'test')

	// Start from end (finds nothing)
	tst_find_from(word, text, 11, -1, 'none')

	// Out of bounds
	tst_find_from(word, text, 50, -1, 'none')

	// Start exactly at match position
	tst_find_from(word, text, 5, 5, 'test')
}

fn test_replace() {
	println('\n--- Testing replace() ---')

	// Simple replacement
	tst_replace(r'\d+', 'abc 123 def', 'NUM', 'abc NUM def')
	tst_replace(r'\d+', 'id 42 and 7', '[$0]', 'id [42] and 7')
	tst_replace(r'id (\d+)', 'id 42', '$0 ($1) $0', 'id 42 (42) id 42')

	// Group substitution
	tst_replace(r'(\w+), (\w+)', 'Doe, John', '$2 $1', 'John Doe')

	// Multiple replacements?
	// The current replace() implementation in the provided code
	// usually replaces the FIRST occurrence (based on find()).
	// Let's verify:
	tst_replace(r'a', 'bananas', 'o', 'bonanas')

	tst_replace(r'(^[#.]+)|([#.]+$)', r'_#abc.#_ab#', '*', '_#abc.#_ab*')

	// Invalid group index (should ignore or remove)
	tst_replace(r'(\d+)', '123', 'Num: $9', 'Num: ')
}

/*
fn test_stress_vm() {
	println('\n--- Testing VM Stability (Stress Test) ---')
	// Recursive engines often crash on patterns like (a*)* or very long strings
	// if not carefully managed. The VM should handle this via heap stack.
	
	long_text := 'a'.repeat(2000)
	tst_find(r'a+', long_text, long_text)
	
	println('  [Pass] Long string match')
	
	// Backtracking stress
	// Pattern: (a+)+b matching aaaaa....a (fails)
	// This forces extensive backtracking.
	short_text := 'a'.repeat(25)
	mut r := pcre.compile(r'(a+)+b') or { panic(err) }
	r.max_stack_depth = 4000 // increase the stack depth for this test
	res := r.find(short_text)
	assert res == none
	println('  [Pass] Backtracking stress test')
}
*/

// --- Existing Tests ---

fn test_flags() {
	println('\n--- Testing Flags ((?i), (?m), (?s)) ---')

	// 1. Case Insensitive (?i)
	caseless_cat := compile_test_pattern('(?i)cat')
	tst_find_compiled(caseless_cat, 'Cat', 'Cat')
	tst_find('(?i)CAT', 'cat', 'cat')
	tst_find('(?i)[a-z]+', 'UPPER', 'UPPER') // char class expansion
	caseless_x := compile_test_pattern('(?i)x')
	tst_find_compiled(caseless_x, 'X', 'X')
	tst_find_compiled(caseless_x, 'y', 'none')

	// Mixed (flag applies to subsequent tokens)
	caseless_suffix := compile_test_pattern('c(?i)at')
	tst_find_compiled(caseless_suffix, 'cAT', 'cAT')
	tst_find_compiled(caseless_suffix, 'Cat', 'none') // first 'c' is case-sensitive

	// 2. Multiline (?m)
	// ^ matches start of line
	line_start := compile_test_pattern('(?m)^line2')
	tst_find_compiled(line_start, 'line1\nline2', 'line2')
	tst_find('^line2', 'line1\nline2', 'none') // Default: matches only start of string

	// $ matches end of line
	tst_find('(?m)line1$', 'line1\nline2', 'line1')
	tst_find('line1$', 'line1\nline2', 'none') // Default: matches only end of string
	tst_find('(?m)(?:foobar\\nfoobar\\nfoo|quux)', 'foobar\nfoobar\nfoo quux',
		'foobar\nfoobar\nfoo')
	tst_find('^(?P<indent>\\s*)a=(?P<value>(?ms:[(].*?[)])|.*?)$', '	a=(\n		a\n	)', '	a=(\n		a\n	)')

	// 3. Dot-all / Singleline (?s)
	// . matches newline
	tst_find('(?s)a.b', 'a\nb', 'a\nb')
	tst_find('a.b', 'a\nb', 'none') // Default: . does not match \n

	// 4. Combined Flags (?im)
	tst_find('(?im)^line2', 'LINE1\nLINE2', 'LINE2')

	// --- Negative Tests (Flags) ---
	tst_find_compiled(caseless_cat, 'dog', 'none')
	tst_find_compiled(line_start, 'line1 line2', 'none') // Not at start of line
}

fn test_word_boundaries() {
	println('\n--- Testing Word Boundaries (\\b and \\B) ---')

	// 1. Word Boundary (\b)
	cat_start := compile_test_pattern('\\bcat')
	tst_find_compiled(cat_start, 'cat', 'cat')
	tst_find_compiled(cat_start, 'concat', 'none')
	tst_find_compiled(cat_start, 'catapult', 'cat')

	cat_end := compile_test_pattern('cat\\b')
	tst_find_compiled(cat_end, 'cat', 'cat')
	tst_find_compiled(cat_end, 'concat', 'cat')
	tst_find_compiled(cat_end, 'catapult', 'none')

	whole_cat := compile_test_pattern('\\bcat\\b')
	tst_find_compiled(whole_cat, 'cat', 'cat')
	tst_find_compiled(whole_cat, 'a cat is here', 'cat')
	tst_find_compiled(whole_cat, 'concat', 'none')
	tst_find_compiled(whole_cat, 'catapult', 'none')

	whole_test := compile_test_pattern('\\btest\\b')
	tst_find_compiled(whole_test, 'test.', 'test')
	tst_find_compiled(whole_test, '(test)', 'test')

	// 2. Non-Word Boundary (\B)
	a_inside_word := compile_test_pattern('a\\B')
	tst_find_compiled(a_inside_word, 'ab', 'a')
	tst_find_compiled(a_inside_word, 'a.', 'none')
	cat_inside_word := compile_test_pattern('\\Bcat')
	tst_find_compiled(cat_inside_word, 'concat', 'cat')
	tst_find_compiled(cat_inside_word, 'cat', 'none')
	tst_find('cat\\B', 'catapult', 'cat')

	// --- Negative Tests (Word Boundaries) ---
	tst_find('\\b\\w+\\b', '... ...', 'none')
	tst_find('\\B', 'a', 'none')
}

fn test_anchors() {
	println('\n--- Testing Anchors (^ and $) ---')

	// 1. Start of String (^)
	abc_at_start := compile_test_pattern('^abc')
	tst_find_compiled(abc_at_start, 'abc', 'abc')
	tst_find_compiled(abc_at_start, 'abcdef', 'abc')
	tst_find_compiled(abc_at_start, 'abc abc', 'abc')
	digits_at_start := compile_test_pattern('^\\d+')
	tst_find_compiled(digits_at_start, '123 text', '123')

	// 2. End of String ($)
	xyz_at_end := compile_test_pattern('xyz$')
	tst_find_compiled(xyz_at_end, 'xyz', 'xyz')
	tst_find_compiled(xyz_at_end, 'abcxyz', 'xyz')
	digits_at_end := compile_test_pattern('\\d+$')
	tst_find_compiled(digits_at_end, 'text 123', '123')

	// 3. Both Anchors (^...$)
	whole_hello := compile_test_pattern('^hello$')
	tst_find_compiled(whole_hello, 'hello', 'hello')

	// 4. Zero-width matches
	tst_find('^', 'abc', '')
	tst_find('$', 'abc', '')

	// 5. Anchors with Alternation
	a_at_start_or_b_at_end := compile_test_pattern('^a|b$')
	tst_find_compiled(a_at_start_or_b_at_end, 'apple', 'a')
	tst_find_compiled(a_at_start_or_b_at_end, 'blob', 'b')

	// 6. Anchors with Groups
	whole_abc_run := compile_test_pattern('^(abc)+$')
	tst_find_compiled(whole_abc_run, 'abcabc', 'abcabc')

	// --- Negative Tests (Anchors) ---
	tst_find_compiled(abc_at_start, 'xyzabc', 'none')
	tst_find_compiled(digits_at_start, 'text 123', 'none')
	tst_find_compiled(xyz_at_end, 'xyzabc', 'none')
	tst_find_compiled(digits_at_end, '123 text', 'none')
	tst_find_compiled(whole_hello, 'hello world', 'none')
	tst_find_compiled(whole_hello, 'say hello', 'none')
	tst_find_compiled(a_at_start_or_b_at_end, 'cba', 'none')
	tst_find_compiled(whole_abc_run, 'abcabcx', 'none')
	tst_find('^$', 'a', 'none')
}

fn test_regex() {
	println('\n--- Testing Basic Features ---')
	optional_a := compile_test_pattern('a?b')
	tst_find_compiled(optional_a, 'ab', 'ab')
	tst_find_compiled(optional_a, 'b', 'b')
	required_a := compile_test_pattern('a+b')
	tst_find_compiled(required_a, 'aaab', 'aaab')
	tst_find('a*b', 'b', 'b')
	digits := compile_test_pattern('\\d+')
	tst_find_compiled(digits, '123 abc', '123')

	println('\n--- Testing Character Classes ---')
	word_chars := compile_test_pattern('\\w+')
	tst_find_compiled(word_chars, 'word1_ and', 'word1_')
	tst_find('\\W+', ' and', ' ')
	spaces := compile_test_pattern('\\s+')
	tst_find_compiled(spaces, '          start', '          ')
	tst_find('\\d{3}-\\d{4}', 'call 555-1234 now', '555-1234')
	non_digits := compile_test_pattern('\\D+')
	tst_find_compiled(non_digits, 'call 555', 'call ')
	lowercase := compile_test_pattern('\\a+')
	tst_find_compiled(lowercase, 'lowercase', 'lowercase')
	uppercase := compile_test_pattern('\\A+')
	tst_find_compiled(uppercase, 'UPPER', 'UPPER')

	println('\n--- Testing Alternation (|) ---')
	cat_or_dog := compile_test_pattern('cat|dog')
	tst_find_compiled(cat_or_dog, 'the dog says meow', 'dog')
	tst_find('a(b|c)d', 'acd', 'acd')
	tst_find('apple|apply', 'I want to apply', 'apply')

	println('\n--- Testing Custom Character Classes ([...]) ---')
	tst_find('[aeiou]', 'hello world', 'e')
	tst_find('gr[ae]y', 'the color grey', 'grey')
	tst_find('[^aeiou]+', 'rhythm', 'rhythm')
	tst_find('[a-z]+', 'lowercase123', 'lowercase')
	tst_find('[a-zA-Z0-9_]+', 'word_1_with_everything', 'word_1_with_everything')

	println('\n--- Testing Unicode ---')
	tst_find('日本語', 'Text containing 日本語.', '日本語')
	tst_find('h.llo', 'héllo wørld', 'héllo')
	tst_find('(é)+', 'cafééé', 'ééé')
	tst_find('😀+', 'Happy 😀😀 day', '😀😀')

	println('\n--- Testing fullmatch() ---')
	tst_fullmatch(digits, '12345', '12345')
	tst_fullmatch(compile_test_pattern('(?s).*'), 'Any content including 😀', 'Any content including 😀')

	// --- Negative Tests (Basic) ---
	literal_abc := compile_test_pattern('abc')
	tst_find_compiled(literal_abc, 'ab', 'none')
	tst_find_compiled(literal_abc, 'acb', 'none')
	tst_find_compiled(required_a, 'b', 'none')
	tst_find_compiled(digits, 'abc', 'none')
	tst_find_compiled(non_digits, '123', 'none')
	tst_find_compiled(word_chars, '@#$', 'none')
	tst_find_compiled(spaces, 'Text', 'none')
	tst_find_compiled(lowercase, 'UPPERCASE', 'none')
	tst_find_compiled(uppercase, 'lowercase', 'none')
	tst_find_compiled(cat_or_dog, 'bird', 'none')
	tst_find('[0-9]', 'a', 'none')
	tst_find('[^0-9]', '1', 'none')
	tst_fullmatch(digits, '12345abc', 'none')
	tst_fullmatch(digits, 'abc12345', 'none')

	println('\n--- Testing Compilation Errors ---')
	tst_compile_error('a++')
	tst_compile_error('[a-z')
	tst_compile_error('a|')
}

fn test_complex_quantifiers() {
	println('\n--- Testing Complex Quantifiers (+, *, ?) ---')

	a_run := compile_test_pattern('a+')
	tst_find_compiled(a_run, 'aaaaa', 'aaaaa')
	a_run_then_b := compile_test_pattern('a+b')
	tst_find_compiled(a_run_then_b, 'aaaaab', 'aaaaab')

	any_x_then_y := compile_test_pattern('x*y')
	tst_find_compiled(any_x_then_y, 'y', 'y')
	tst_find_compiled(any_x_then_y, 'xy', 'xy')
	tst_find_compiled(any_x_then_y, 'xxxy', 'xxxy')

	color_or_colour := compile_test_pattern('colou?r')
	tst_find_compiled(color_or_colour, 'color', 'color')
	tst_find_compiled(color_or_colour, 'colour', 'colour')
	optional_x_then_y := compile_test_pattern('x?y')
	tst_find_compiled(optional_x_then_y, 'xy', 'xy')
	tst_find_compiled(optional_x_then_y, 'y', 'y')

	ab_run := compile_test_pattern('(ab)+')
	tst_find_compiled(ab_run, 'ababab', 'ababab')
	tst_find('(ha)+', 'hahaha!', 'hahaha')

	tst_find('(cat|dog)+', 'catdogcat', 'catdogcat')
	tst_find('(a|b)+', 'abaabbba', 'abaabbba')

	digits := compile_test_pattern('[0-9]+')
	tst_find_compiled(digits, 'Order 12345', '12345')
	tst_find('[a-z]*', '123', '')

	// --- Negative Tests (Complex Quantifiers) ---
	tst_find_compiled(a_run, '', 'none')
	tst_find_compiled(a_run, 'b', 'none')
	tst_find_compiled(a_run_then_b, 'aaac', 'none')
	tst_find_compiled(optional_x_then_y, 'x', 'none')
	tst_find_compiled(ab_run, 'ac', 'none')
	tst_find_compiled(digits, 'abc', 'none')
}

fn test_range_quantifiers() {
	println('\n--- Testing Range Quantifiers {m,n} ---')

	exactly_three := compile_test_pattern('a{3}')
	tst_find_compiled(exactly_three, 'aaa', 'aaa')
	tst_find_compiled(exactly_three, 'aaaa', 'aaa')

	at_least_two := compile_test_pattern('a{2,}')
	tst_find_compiled(at_least_two, 'aa', 'aa')
	tst_find_compiled(at_least_two, 'aaaaa', 'aaaaa')

	at_most_three := compile_test_pattern('a{,3}')
	tst_find_compiled(at_most_three, 'aaaa', 'aaa')
	tst_find_compiled(at_most_three, 'aa', 'aa')
	tst_find_compiled(at_most_three, '', '')

	two_to_four := compile_test_pattern('a{2,4}')
	tst_find_compiled(two_to_four, 'aa', 'aa')
	tst_find_compiled(two_to_four, 'aaa', 'aaa')
	tst_find_compiled(two_to_four, 'aaaa', 'aaaa')
	tst_find_compiled(two_to_four, 'aaaaa', 'aaaa')

	number_and_code := compile_test_pattern(r'\d{2,4}-\w{2}')
	tst_find_compiled(number_and_code, '123-ab', '123-ab')
	tst_find_compiled(number_and_code, '12345-ab', '2345-ab')

	// --- Negative Tests (Range Quantifiers) ---
	tst_find_compiled(exactly_three, 'aa', 'none')
	tst_find_compiled(at_least_two, 'a', 'none')
	tst_find_compiled(two_to_four, 'a', 'none')
	tst_find_compiled(number_and_code, '1-ab', 'none')
	tst_find_compiled(number_and_code, '123-a', 'none')
}

fn test_named_groups() {
	println('\n--- Testing Named Groups ---')

	pattern := '(?P<year>\\d{4})-(?P<month>\\d{2})'
	text := 'Date: 2025-01'
	r := pcre.compile(pattern) or { panic(err) }
	m := r.find(text) or { panic('Match not found') }

	assert m.groups[0] == '2025'
	assert m.groups[1] == '01'

	assert r.group_by_name(m, 'year') == '2025'
	assert r.group_by_name(m, 'month') == '01'
	assert r.group_by_name(m, 'missing') == ''

	nested_pat := '(?P<entry>key: (?P<val>\\d+))'
	nested_txt := 'List [ key: 99 ]'
	r_nested := pcre.compile(nested_pat) or { panic(err) }
	m_nested := r_nested.find(nested_txt) or { panic('Match not found') }

	println('Nested: entry="${r_nested.group_by_name(m_nested, 'entry')}", val="${r_nested.group_by_name(m_nested, 'val')}"')
	assert r_nested.group_by_name(m_nested, 'entry') == 'key: 99'
	assert r_nested.group_by_name(m_nested, 'val') == '99'

	pattern_mixed := '(?P<key>\\w+): (\\d+)'
	text_mixed := 'Price: 100'
	r_mixed := pcre.compile(pattern_mixed) or { panic(err) }
	m_mixed := r_mixed.find(text_mixed) or { panic('Match not found') }

	assert m_mixed.groups[0] == 'Price'
	assert m_mixed.groups[1] == '100'
	assert r_mixed.group_by_name(m_mixed, 'key') == 'Price'

	p_seq := '(?P<a>a)(?P<b>b)(?P<c>c)'
	t_seq := 'abc'
	r_seq := pcre.compile(p_seq) or { panic(err) }
	m_seq := r_seq.find(t_seq) or { panic('Match not found') }
	assert r_seq.group_by_name(m_seq, 'a') == 'a'
	assert r_seq.group_by_name(m_seq, 'b') == 'b'
	assert r_seq.group_by_name(m_seq, 'c') == 'c'

	// --- Negative Tests (Named Groups) ---
	if _ := r.find('Date: 99-01') {
		assert false, 'Should not match'
	} else {
		println('Found: none (Expected: none)')
	}
	tst_find('(?P<id>\\d+)', 'abc', 'none')
}

fn test_non_capturing_groups() {
	println('\n--- Testing Non-Capturing Groups ---')

	alternation_then_c := compile_test_pattern('(?:a|b)c')
	tst_find_with_groups(alternation_then_c, 'ac', 'ac', [])

	tst_find_with_groups(compile_test_pattern('(a)(?:b)(c)'), 'abc', 'abc', ['a', 'c'])

	tst_find_with_groups(compile_test_pattern('(a(?:b)c)'), 'abc', 'abc', ['abc'])

	tst_find_with_groups(compile_test_pattern('(?:header): (\\d+)'), 'header: 123', 'header: 123', ['123'])

	tst_find_with_groups(compile_test_pattern('(?:a(?:.*c))'), 'abc', 'abc', [])
	tst_find_with_groups(compile_test_pattern('(?:a(.*c))'), 'abc', 'abc', ['bc'])
	tst_find_with_groups(compile_test_pattern('(?m)(?:a(?:.*c))'), 'abc', 'abc', [])
	tst_find_with_groups(compile_test_pattern('(?m)(?:a(.*c))'), 'abc', 'abc', ['bc'])

	// --- Negative Tests (Non-Capturing Groups) ---
	tst_find_compiled(alternation_then_c, 'dc', 'none')
	tst_find('(?:a)b', 'c', 'none')
}

// --- Helper Functions ---

fn compile_test_pattern(pattern string) pcre.Regex {
	return pcre.compile(pattern) or { panic(err) }
}

fn tst_find(pattern string, text string, expected string) {
	print('[find] Pattern: "${pattern}", Text: "${text}" -> ')
	r := pcre.compile(pattern) or {
		println('Compile error: ${err}')
		assert false, 'Unexpected compile error: ${err}'
		return
	}
	match_res := r.find(text)
	check_result(match_res, expected)
}

fn tst_find_compiled(r &pcre.Regex, text string, expected string) {
	print('[find] Pattern: "${r.pattern}", Text: "${text}" -> ')
	check_result(r.find(text), expected)
}

fn tst_find_all(r &pcre.Regex, text string, expected []string) {
	print('[find_all] Pattern: "${r.pattern}", Text: "${text}" -> ')
	matches := r.find_all(text)

	mut res_strs := []string{}
	for m in matches {
		res_strs << m.text
	}

	println('Found: ${res_strs}')
	assert res_strs == expected
}

fn tst_find_from(r &pcre.Regex, text string, start int, expected_pos int, expected_text string) {
	print('[find_from] Pattern: "${r.pattern}", Start: ${start} -> ')
	match_res := r.find_from(text, start)

	if match_res != none {
		println('Found: "${match_res.text}" at ${match_res.start}')
		assert match_res.text == expected_text
		assert match_res.start == expected_pos
	} else {
		println('Found: none')
		assert expected_text == 'none'
	}
}

fn tst_replace(pattern string, text string, repl string, expected string) {
	print('[replace] Pattern: "${pattern}", Repl: "${repl}" -> ')
	r := pcre.compile(pattern) or { panic(err) }
	res := r.replace(text, repl)
	println('Result: "${res}"')
	assert res == expected
}

fn tst_fullmatch(r &pcre.Regex, text string, expected string) {
	print('[fullmatch] Pattern: "${r.pattern}", Text: "${text}" -> ')
	match_res := r.fullmatch(text)
	check_result(match_res, expected)
}

fn check_result(match_res ?pcre.Match, expected string) {
	if match_res != none {
		println('Found: "${match_res.text}" (Expected: "${expected}")')
		assert match_res.text == expected
	} else {
		println('Found: none (Expected: "${expected}")')
		assert expected == 'none'
	}
}

fn tst_find_with_groups(r &pcre.Regex, text string, expected_match string, expected_groups []string) {
	print('[find+groups] Pattern: "${r.pattern}", Text: "${text}" -> ')
	match_res := r.find(text)
	if match_res != none {
		println('Found: "${match_res.text}", Groups: ${match_res.groups}')
		assert match_res.text == expected_match
		assert match_res.groups == expected_groups
	} else {
		println('Found: none')
		assert false // Should have found a match_res
	}
}

fn tst_compile_error(pattern string) {
	print('[compile_error] Pattern: "${pattern}" -> ')
	_ := pcre.compile(pattern) or {
		println('Caught expected error: ${err}')
		return
	}
	println('Error: Did not get a compilation error!')
	assert false
}

fn test_non_greedy_quantifiers() {
	println('\n--- Testing Non-Greedy Quantifiers (*?, +?, ??, {m,n}?) ---')

	// 1. Lazy Star (*?)
	// Should stop at the first closing '>' (minimal match)
	tst_find(r'<.*?>', '<div>content</div>', '<div>')
	// Contrast with greedy (default) which consumes until the last '>'
	tst_find(r'<.*>', '<div>content</div>', '<div>content</div>')

	// 2. Lazy Plus (+?)
	// Should match minimal characters (1 'a') to satisfy the constraint
	tst_find(r'a+?', 'aaaaa', 'a')
	// Forced expansion: Must match all 'a's to finally match 'b' (backtracking test)
	tst_find(r'a+?b', 'aaab', 'aaab')

	// 3. Lazy Question Mark (??)
	// Should match empty string (prefers 0 occurrences over 1)
	tst_find(r'a??', 'a', '')
	// Contextual: 'u' is lazy (prefers skip), matches 'color' immediately
	lazy_color_or_colour := compile_test_pattern(r'colou??r')
	tst_find_compiled(lazy_color_or_colour, 'color', 'color')
	// Contextual: 'u' is lazy, tries skip, fails to match 'r', backtracks to match 'u'
	tst_find_compiled(lazy_color_or_colour, 'colour', 'colour')

	// 4. Lazy Range ({m,n}?)
	// Should match minimum required (2 digits)
	tst_find(r'\d{2,5}?', '123456789', '12')
	// Contrast with greedy which matches maximum (5 digits)
	tst_find(r'\d{2,5}', '123456789', '12345')

	// 5. Complex/Real-world Case (User report)
	// Escaped characters + lazy capture group
	// Should match only '$t(common.hello)', not the span to the second ')'
	tst_find(r'\$t\((.*?)\)', r'$t(common.hello) dear $t(common.name)', r'$t(common.hello)')

	// --- Negative / Edge Cases ---

	// Lazy quantifier with no termination in string should match nothing/min if possible,
	// but since it's "find", it grabs the first valid match.
	tst_find(r'x.*?y', 'x123y456y', 'x123y') // Stops at first y

	// Anchor interaction: ^.*?b
	// Matches from start, .*? expands lazily until it hits 'b'
	tst_find(r'^.*?b', '123b', '123b')

	// Ensure lazy doesn't cause failure when a greedy match would succeed (correct backtracking)
	// Pattern wants to match "a" lazily, but must consume "a" to satisfy the final "a"
	tst_find(r'a?a', 'a', 'a')
	tst_find(r'a??a', 'a', 'a')
}

fn test_compatibility_layer() {
	// Test new_regex (alias for compile)
	// Passing '0' as the second argument to simulate the ignored C-flag argument
	pattern := r'(\w+)\s+(\d+)'
	re := pcre.new_regex(pattern, 0) or {
		assert false, 'new_regex failed to compile: ${err}'
		return
	}

	text := 'item 42 ignored item 99'

	// Test match_str (alias for find_from)
	// We start searching from index 0. The third argument '0' is the ignored option flag.
	// This should match "item 42"
	m1 := re.match_str(text, 0, 0) or {
		assert false, 'match_str failed to find match'
		return
	}

	// Test get()
	// Index 0 should be the full text of the match
	full_match := m1.get(0) or { '' }
	assert full_match == 'item 42'

	// Index 1 should be the first capture group (\w+)
	group_1 := m1.get(1) or { '' }
	assert group_1 == 'item'

	// Index 2 should be the second capture group (\d+)
	group_2 := m1.get(2) or { '' }
	assert group_2 == '42'

	// Index 3 should be none (out of bounds)
	if _ := m1.get(3) {
		assert false, 'get(3) should return none for 2 groups'
	}

	// Test get_all()
	// Should return ['item 42', 'item', '42']
	all_captures := m1.get_all()
	assert all_captures.len == 3
	assert all_captures[0] == 'item 42'
	assert all_captures[1] == 'item'
	assert all_captures[2] == '42'

	// Test match_str with a specific start index
	// Start searching after "item 42" (length is 7)
	// This should match "item 99"
	m2 := re.match_str(text, 7, 0) or {
		assert false, 'match_str failed to find second match from offset'
		return
	}

	assert m2.get(0) or { '' } == 'item 99'
	assert m2.get(2) or { '' } == '99'

	// Test match_str failure case
	// Start searching at the very end of string
	no_match := re.match_str(text, text.len, 0)
	if _ := no_match {
		assert false, 'match_str should return none when no match is found'
	}
}

fn test_hex_escapes() {
	// \xHH — two hex digits
	tst_find(r'\x41', 'ABC', 'A') // 0x41 = 'A'
	tst_find(r'\x61', 'abc', 'a') // 0x61 = 'a'
	tst_find(r'\x41+', 'AAAB', 'AAA')
	tst_find(r'\x20\x41', ' A test', ' A') // space + 'A'

	// \XHHHH — four hex digits (Unicode codepoint)
	tst_find(r'\X0041', 'ABC', 'A') // U+0041 = 'A'
	tst_find(r'\X0061', 'abc', 'a') // U+0061 = 'a'
	tst_find(r'\X03B1', 'αβγ', 'α') // U+03B1 = 'α'

	// Mix with other escapes
	tst_find(r'\x48\x65\x6C\x6C\x6F', 'Hello World', 'Hello') // \x48\x65\x6C\x6C\x6F = "Hello"

	// Invalid hex escape compile errors
	tst_compile_error(r'\x4') // only 1 digit
	tst_compile_error(r'\xGG') // invalid hex chars
	tst_compile_error(r'\X004') // only 3 digits
}

fn test_duplicate_named_groups() {
	// Compile error: same name used twice
	tst_compile_error(r'(?P<id>\d+)-(?P<id>\w+)')
	// Different names are fine
	r := pcre.compile(r'(?P<a>\d+)-(?P<b>\w+)') or {
		assert false, 'Should compile: ${err}'
		return
	}
	m := r.find('12-abc') or {
		assert false, 'Should match'
		return
	}
	assert r.group_by_name(m, 'a') == '12'
	assert r.group_by_name(m, 'b') == 'abc'
}

fn test_invalid_quantifier_ranges() {
	// min > max is an error
	tst_compile_error(r'a{3,1}')
	tst_compile_error(r'a{5,2}')
	// negative min-like patterns (parsed as 0)
	// {0,0} should compile and match empty string
	r := pcre.compile(r'a{0,0}b') or {
		assert false, 'Should compile: ${err}'
		return
	}
	m := r.find('b') or {
		assert false, 'Should match'
		return
	}
	assert m.text == 'b'
}

fn test_find_all_utf8_safety() {
	// find_all with an empty-matching pattern must not get stuck inside a multi-byte rune
	r := pcre.compile(r'x*') or { panic(err) }
	matches := r.find_all('aé') // 'é' is 2 bytes (0xC3 0xA9)
	// Every result start/end must align on a rune boundary
	for m in matches {
		text_bytes := 'aé'.bytes()
		if m.start < text_bytes.len {
			// byte at start must not be a UTF-8 continuation byte
			assert (text_bytes[m.start] & 0xC0) != 0x80, 'Misaligned match start at ${m.start}'
		}
	}
	// find_all should not infinite-loop on emoji
	r2 := pcre.compile(r'y*') or { panic(err) }
	matches2 := r2.find_all('😀!')
	assert matches2.len > 0
}

fn test_escapes_in_bracket_classes() {
	// class escapes inside [...] add their whole set
	tst_find(r'[\w.-]+', '<john.doe-1@x>', 'john.doe-1')
	tst_find(r'[\d]+', 'abc 123', '123')
	tst_find(r'[\s,]+', 'a , b', ' , ')
	tst_find(r'[\W]+', 'ab, cd', ', ')
	tst_find(r'[\D]+', '12ab34', 'ab')
	tst_find(r'[\S]+', '  ab  ', 'ab')
	tst_find(r'[^\w]+', 'ab, cd', ', ')
	tst_find(r'[^\d\s]+', '1 2 ab 3', 'ab')
	tst_find(r'[\a\d]+', 'AB1ab2C', '1ab2')
	tst_find(r'[\A]+', 'abCDe', 'CD')
	tst_find(r'[\w]', '\\', 'none')
	// \W, \D and \S also hold every non-ASCII rune
	tst_find(r'[\Wa]+', 'xa,éa', 'a,éa')
	tst_find(r'[^\W]+', 'é_x1é', '_x1')
	// other escapes stand for one character
	tst_find(r'[\]\\]+', 'a]\\b', ']\\')
	tst_find(r'[\-\.]+', 'a.-b', '.-')
	tst_find(r'[\t\n\r]+', 'a\t\n\rb', '\t\n\r')
	tst_find(r'[\x41-\x43]+', 'xABCD', 'ABC')
	tst_find(r'[\X00e9]+', 'café', 'é')
	tst_find(r'(?i)[\aé]+', '9Aéz!', 'Aéz')
	tst_find(r'[\b]+', 'ab\x08c', '\x08')
	tst_find(r'[\f\v\0]+', '\x0c\x0b\x00\\fv0', 'fv0')
	// a '-' next to a class escape is literal, as in Perl
	tst_find(r'[a-\d]+', 'x-a1', '-a1')
	tst_find(r'[\w-z]+', '!x-9?', 'x-9')
	tst_compile_error(r'[\]')
	tst_compile_error(r'[a\]')
	tst_compile_error(r'[a\')
	tst_compile_error(r'[\x4]')
	// the hex escapes share one parser inside and outside a class
	if _ := pcre.compile(r'\X004') {
		assert false
	} else {
		assert err.msg() == r'\X requires exactly 4 hex digits'
	}
	if _ := pcre.compile(r'[\xG1]') {
		assert false
	} else {
		assert err.msg() == r'Invalid hex escape \xG1'
	}
	// invalid UTF-8 inside a class fails to compile instead of looping, and
	// invalid UTF-8 in a subject does not produce a zero-width class match
	bad_utf8 := [u8(0x80)].bytestr()
	tst_compile_error('[${bad_utf8}]')
	tst_compile_error('[\\${bad_utf8}]')
	tst_find(r'[\W]', bad_utf8, 'none')
	tst_find(r'[^\W]', bad_utf8, 'none')
}

struct EmptyLoopCase {
	pattern string
	text    string
	start   int
	end     int
	groups  []string
}

// An unbounded loop stops when an iteration matches the empty string.
// The expected results are those of Perl and Python's re module.
const empty_loop_cases = [
	EmptyLoopCase{'(?:(?:)+?)+', '', 0, 0, []},
	EmptyLoopCase{'(?:(?:)+?)+', 'aa', 0, 0, []},
	EmptyLoopCase{'(?:(?:a?)+?)+', 'aa', 0, 2, []},
	EmptyLoopCase{'(?:(?:a?)*?)+', 'aa', 0, 0, []},
	EmptyLoopCase{'(?:(?:a?){1,}?)+', 'aa', 0, 2, []},
	EmptyLoopCase{'(?i).{0}((?:$)+?)+', '  bcab\n_A', 9, 9, ['']},
	EmptyLoopCase{'(?:a??)+', 'aa', 0, 0, []},
	EmptyLoopCase{'(a|)+', 'aab', 0, 2, ['']},
	EmptyLoopCase{'(a*)+', 'b', 0, 0, ['']},
	EmptyLoopCase{'(a*)*b', 'aab', 0, 3, ['']},
	EmptyLoopCase{'(a|b?)+c', 'abbc', 0, 4, ['']},
	EmptyLoopCase{'(?:a|\\b)+x', 'aax', 0, 3, []},
	EmptyLoopCase{'(?:x*?)*y', 'xxy', 0, 3, []},
	EmptyLoopCase{'(ab)+', 'ababx', 0, 4, ['ab']},
]

fn test_loops_stop_after_an_empty_iteration() {
	for c in empty_loop_cases {
		r := pcre.compile(c.pattern) or { panic(err) }
		m := r.find(c.text) or {
			assert false, '${c.pattern} found no match in ${c.text}'
			continue
		}
		assert m.start == c.start, c.pattern
		assert m.end == c.end, c.pattern
		assert m.groups == c.groups, c.pattern
	}
}

fn test_empty_loop_slots_preserve_backtracking_capacity() {
	text := 'a'.repeat(800)
	r := pcre.compile('^a*(?:b?)*$')!
	m := r.find(text) or { panic('expected a match at the default depth') }
	assert m.text == text

	mut captured := pcre.compile('^(a*)(?:b?)*(?:c?)*$')!
	captured.max_stack_depth = 3600
	c := captured.find(text) or { panic('expected a match at the configured depth') }
	assert c.groups == [text]
}

fn test_empty_loop_respects_small_stack_depth() {
	mut r := pcre.compile('^a*(?:b?)*$')!
	for depth in [0, 2, 16] {
		r.max_stack_depth = depth
		assert r.find('a'.repeat(20)) == none
	}
}

fn test_fullmatch_tries_the_longer_alternatives() {
	// The first match from the start is shorter than the text, but another one covers it.
	tst_fullmatch(compile_test_pattern('a|ab'), 'ab', 'ab')
	tst_fullmatch(compile_test_pattern('a*?'), 'aaa', 'aaa')
	tst_fullmatch(compile_test_pattern('.+?[^a]*.*?'), 'cabbcc1x', 'cabbcc1x')
	tst_fullmatch(compile_test_pattern('(\\w+?)(\\d*)'), 'ab12', 'ab12')
	m := compile_test_pattern('(\\w+?)(\\d*)').fullmatch('ab12') or { panic('no match') }
	assert m.groups == ['ab', '12']
	tst_fullmatch(compile_test_pattern('a|ab'), 'abc', 'none')
	tst_fullmatch(compile_test_pattern('a*?'), 'aab', 'none')
}
