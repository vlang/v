// Tests for string methods and utf8 helpers that the existing tests do not exercise.
module builtin

fn test_string_bool_and_compare() {
	assert 'true'.bool()
	assert 't'.bool()
	assert !'false'.bool()
	assert !'1'.bool()
	assert 'abc'.compare('abd') == -1
	assert 'abc'.compare('abc') == 0
	assert 'abd'.compare('abc') == 1
}

fn test_string_split_n_and_split_next() {
	assert 'a,b,c,d'.split_n(',', 2) == ['a', 'b,c,d']
	assert 'a,b,c'.split_n(',', 0) == ['a', 'b', 'c']
	mut pos := 0
	s := 'a::b::c'
	assert s.split_next('::', &pos) == 'a'
	assert s.split_next('::', &pos) == 'b'
	assert s.split_next('::', &pos) == 'c'
	assert pos == s.len + 1
	mut byte_pos := 0
	assert 'x,y'.split_next(',', &byte_pos) == 'x'
	assert 'x,y'.split_next(',', &byte_pos) == 'y'
}

fn test_string_substr_or_and_with_check() {
	assert 'hello'.substr_or(1, 3, 'x') == 'el'
	assert 'hello'.substr_or(1, 99, 'x') == 'x'
	assert 'hello'.substr_or(-1, 2, 'x') == 'x'
	assert 'hello'.substr_or(2, max_i32, 'x') == 'llo'
	res := 'hello'.substr_with_check(1, 3) or { 'fallback' }
	assert res == 'el'
	bad := 'hello'.substr_with_check(1, 99) or { 'fallback' }
	assert bad == 'fallback'
	full := 'hello'.substr_with_check(0, 5) or { '' }
	assert full == 'hello'
}

fn test_string_count() {
	assert 'banana'.count('a') == 3
	assert 'banana'.count('na') == 2
	assert 'banana'.count('x') == 0
	assert 'banana'.count('') == 0
	assert ''.count('a') == 0
}

fn test_string_trims() {
	assert '  hello  '.trim_space() == 'hello'
	assert '\t\n hello \r\n'.trim_space() == 'hello'
	assert '   '.trim_space() == ''
	assert 'WorldHello V'.trim_string_left('World') == 'Hello V'
	assert 'Hello V'.trim_string_left('World') == 'Hello V'
	assert 'Hello VWorld'.trim_string_right('World') == 'Hello V'
	assert 'Hello V'.trim_string_right('World') == 'Hello V'
}

fn test_string_sorts_using_length_and_case_comparators() {
	mut by_len := ['ccc', 'a', 'bb']
	by_len.sort_by_len()
	assert by_len == ['a', 'bb', 'ccc']
	mut ignore_case := ['b', 'A', 'c']
	ignore_case.sort_ignore_case()
	assert ignore_case == ['A', 'b', 'c']
}

fn test_string_str_identity() {
	s := 'some text'
	assert s.str() == s
}

fn test_string_after_char_and_reverse() {
	assert '23:34:45'.after_char(`:`) == '34:45'
	assert 'abcd'.after_char(`:`) == 'abcd'
	assert 'abc'.reverse() == 'cba'
	assert ''.reverse() == ''
	assert 'a'.reverse() == 'a'
}

fn test_byte_classification() {
	assert u8(`F`).is_hex_digit()
	assert u8(`9`).is_hex_digit()
	assert !u8(`g`).is_hex_digit()
	assert u8(`7`).is_oct_digit()
	assert !u8(`8`).is_oct_digit()
	assert u8(`0`).is_bin_digit()
	assert u8(`1`).is_bin_digit()
	assert !u8(`2`).is_bin_digit()
	assert u8(`V`).is_alnum()
	assert u8(`5`).is_alnum()
	assert !u8(`_`).is_alnum()
}

fn test_string_indexing_with_wide_and_negative_indexes() {
	s := 'abc'
	i := i64(1)
	assert s[i] == u8(`b`)
	u := u64(2)
	assert s[u] == u8(`c`)
	neg := -1
	assert s.at_ni(neg) == u8(`c`)
	assert s.at_ni(1) == u8(`b`)
	assert (s[5] or { u8(0) }) == u8(0)
	assert (s[1] or { u8(0) }) == u8(`b`)
}

fn test_utf8_helpers() {
	assert utf8_str_len('hello') == 5
	assert utf8_str_len('') == 0
	assert 'a'.utf32_code() == int(`a`)
	assert 'é'.utf32_code() == 0xe9
	assert '€'.utf32_code() == 0x20ac
	assert '😀'.utf32_code() == 0x1f600
	assert 'abcde'.utf32_code() == 0
}
