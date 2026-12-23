module util

// `repeat`, `index` and `split` cannot travel through comptime_string_scalar:
// their argument is an int bound, a needle with a bool result, or a delimiter
// whose result is a list. They have their own folding entry points.
fn test_comptime_string_repeat_folds_small_repeats() {
	scalar := comptime_string_repeat('ab', '3') or { panic('repeat should fold') }
	assert scalar.typ_text() == 'string'
	assert scalar.value == 'ababab'
	zero := comptime_string_repeat('ab', '0') or { panic('a zero repeat should fold') }
	assert zero.value == ''
	negative := comptime_string_repeat('ab', '-1') or { panic('a negative repeat should fold') }
	assert negative.value == ''
	empty := comptime_string_repeat('', '5') or { panic('an empty repeat should fold') }
	assert empty.value == ''
}

fn test_comptime_string_repeat_refuses_what_it_must_not_materialise() {
	// 300000 * 4 bytes is over the fold limit: the program allocates it once,
	// while the compiler would keep it for the whole build.
	assert comptime_string_repeat('abcd', '300000') == none
	assert comptime_string_repeat('ab', 'not-a-number') == none
	assert comptime_string_repeat('ab', '2147483648') == none
}

fn test_comptime_string_index_reports_whether_the_needle_was_found() {
	scalar, found := comptime_string_index('hello world', 'world')
	assert found
	assert scalar.typ_text() == 'int'
	assert scalar.value == '6'
	first, first_found := comptime_string_index('banana', 'an')
	assert first_found
	assert first.value == '1'
	empty, empty_found := comptime_string_index('hello', '')
	assert empty_found
	assert empty.value == '0'
	_, missing := comptime_string_index('hello', 'xyz')
	assert !missing
}

fn test_comptime_string_split_keeps_empty_parts() {
	assert comptime_string_split('a,b,c', ',') == ['a', 'b', 'c']
	assert comptime_string_split('a,,b,', ',') == ['a', '', 'b', '']
	assert comptime_string_split('abc', '') == ['a', 'b', 'c']
	assert comptime_string_split('', ',') == ['']
	assert comptime_string_split('a b', ' ') == ['a', 'b']
}
