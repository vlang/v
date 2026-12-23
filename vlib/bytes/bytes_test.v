module bytes

import os

const byte_zero = [u8(0)]
const byte_one = [u8(1)]
const byte_two = [u8(2)]
const byte_three = [u8(3)]
const byte_nine = [u8(9)]
const bytes_12 = [u8(1), 2]
const bytes_23 = [u8(2), 3]
const bytes_123 = [u8(1), 2, 3]

fn test_compare_equal() {
	assert compare(bytes_12, [u8(1), 2]) == 0
	assert compare(byte_one, byte_two) == -1
	assert compare(byte_two, byte_one) == 1
	assert compare(byte_one, bytes_12) == -1
}

fn test_equal_contains() {
	assert equal(bytes_12, [u8(1), 2])
	assert !equal(byte_one, byte_two)
	assert contains(bytes_123, bytes_23)
	assert !contains(bytes_12, byte_three)
}

fn test_count() {
	assert count([u8(1), 2, 1, 2], bytes_12) == 2
	assert count(bytes_123, byte_nine) == 0
	assert count(bytes_12, []u8{}) == 3
}

fn test_prefix_suffix_index() {
	assert has_prefix(bytes_123, bytes_12)
	assert !has_prefix(bytes_123, byte_two)
	assert has_suffix(bytes_123, bytes_23)
	assert index([u8(1), 2, 3, 2], byte_two) == 1
	assert index_byte(bytes_123, 3) == 2
	assert index(bytes_12, byte_nine) == -1
}

fn test_join_repeat() {
	assert join([byte_one, bytes_23], byte_zero) == [u8(1), 0, 2, 3]
	assert repeat(bytes_12, 2) == [u8(1), 2, 1, 2]
	assert repeat(byte_one, 0) == []u8{}
}

fn test_replace() {
	data := [u8(1), 2, 1]
	assert replace(data, byte_one, byte_nine, -1) == [u8(9), 2, 9]
	assert replace(data, byte_one, byte_nine, 1) == [u8(9), 2, 1]
}

fn test_split() {
	data := [u8(1), 0, 2, 0, 3]
	assert split(data, byte_zero) == [byte_one, byte_two, byte_three]
	n := split_n(data, byte_zero, 2)
	assert n == [byte_one, [u8(2), 0, 3]]
}

fn test_case_trim() {
	assert to_lower([u8(65), 98]) == [u8(97), 98]
	assert to_upper([u8(97), 66]) == [u8(65), 66]
	assert trim_space([u8(32), 65, 32]) == [u8(65)]
	assert trim([u8(1), 2, 3, 1], byte_one) == bytes_23
	assert trim_prefix(bytes_123, byte_one) == bytes_23
	assert trim_suffix(bytes_123, byte_three) == bytes_12
}

fn test_clone() {
	b := clone(bytes_12)
	assert equal(bytes_12, b)
}

fn test_split_empty_separator_preserves_remainder() {
	s := [u8(0), 0xff, 0xc3, 0xa9]
	assert split_n(s, []u8{}, 1) == [s]
	assert split_n(s, []u8{}, 2) == [byte_zero, [u8(0xff), 0xc3, 0xa9]]
	assert split_n(s, []u8{}, 0) == [][]u8{}
	assert split_n(s, []u8{}, 10) == [byte_zero, [u8(0xff)], [u8(0xc3)], [u8(0xa9)]]
	assert join(split(s, []u8{}), []u8{}) == s
	assert split([]u8{}, []u8{}) == [][]u8{}
	assert split([]u8{}, byte_one) == [[]u8{}]
}

fn test_replace_empty_pattern_matches_byte_boundaries() {
	s := [u8(0xc3), 0xa9, 0xff]
	assert replace(s, []u8{}, byte_zero, -1) == [u8(0), 0xc3, 0, 0xa9, 0, 0xff, 0]
	assert replace(s, []u8{}, byte_zero, 2) == [u8(0), 0xc3, 0, 0xa9, 0xff]
	assert replace(s, []u8{}, byte_zero, 0) == s
	assert replace([]u8{}, []u8{}, [u8(7)], -1) == [u8(7)]
	assert replace(s, []u8{}, []u8{}, -1) == s
}

fn test_raw_bytes_and_empty_inputs() {
	ones := [u8(1), 1, 1]
	pair := [u8(1), 1]
	s := [u8(0), 0xff, 0xc3, 0xa9, `A`, `z`]
	assert count(s, []u8{}) == 7
	assert index(s, [u8(0xa9)]) == 3
	assert index(s, []u8{}) == 0
	assert contains([]u8{}, []u8{})
	assert has_prefix(s, []u8{})
	assert has_suffix(s, []u8{})
	assert to_lower(s) == [u8(0), 0xff, 0xc3, 0xa9, `a`, `z`]
	assert to_upper(s) == [u8(0), 0xff, 0xc3, 0xa9, `A`, `Z`]
	assert trim_space([u8(0xc2), 0xa0, ` `]) == [u8(0xc2), 0xa0]
	assert trim([u8(0xc3), 0xa9, 0xc3], [u8(0xc3)]) == [u8(0xa9)]
	assert repeat(s, -1) == []u8{}
	assert repeat([]u8{}, 100) == []u8{}
	assert repeat([]u8{}, 2147483647) == []u8{}
	assert join([][]u8{}, byte_one) == []u8{}
	assert replace(ones, pair, byte_two, -1) == [u8(2), 1]
	assert count(ones, pair) == 1
}

fn test_results_do_not_alias_inputs() {
	s := [u8(1), 2, 3]
	mut copies := [clone(s), join([s], []u8{}), repeat(s, 1), replace(s, byte_nine, []u8{}, -1),
		replace(s, []u8{}, []u8{}, 0), to_lower(s), to_upper(s), trim_space(s), trim(s, []u8{}),
		trim_prefix(s, byte_nine), trim_suffix(s, byte_nine)]
	for mut copy in copies {
		copy[0] = 9
		assert s == bytes_123
	}
	mut parts := split_n(s, []u8{}, 2)
	parts[1][0] = 9
	assert s == bytes_123
	mut separated := split(s, byte_two)
	separated[0][0] = 9
	assert s == bytes_123
}

const bytes_overflow_probe_arg = '--vtest-bytes-overflow'

fn testsuite_begin() {
	if os.args.len == 2 && os.args[1] == bytes_overflow_probe_arg {
		println(repeat([u8(1), 2], 2147483647))
		exit(0)
	}
}

fn test_repeat_rejects_length_overflow() {
	result := os.exec([os.executable(), bytes_overflow_probe_arg])
	assert result.exit_code != 0
	assert result.output.contains('bytes.repeat: length overflow'), result.output
}

fn literal_bytes(text string) []u8 {
	// Tests only read these views of string literals.
	return unsafe { text.str.vbytes(text.len) }
}

fn test_cut() {
	before, after, found := cut(literal_bytes('a,b,c'), literal_bytes(','))
	assert found
	assert before == literal_bytes('a')
	assert after == literal_bytes('b,c')
	b2, a2, f2 := cut(literal_bytes('abc'), literal_bytes('z'))
	assert !f2
	assert b2 == literal_bytes('abc')
	assert a2.len == 0
}

fn test_cut_prefix() {
	s, ok := cut_prefix(literal_bytes('foobar'), literal_bytes('foo'))
	assert ok
	assert s == literal_bytes('bar')
	s2, ok2 := cut_prefix(literal_bytes('foobar'), literal_bytes('baz'))
	assert !ok2
	assert s2 == literal_bytes('foobar')
}

fn test_cut_suffix() {
	s, ok := cut_suffix(literal_bytes('foobar'), literal_bytes('bar'))
	assert ok
	assert s == literal_bytes('foo')
	s2, ok2 := cut_suffix(literal_bytes('foobar'), literal_bytes('baz'))
	assert !ok2
	assert s2 == literal_bytes('foobar')
}

fn test_fields() {
	assert fields(literal_bytes('  a b  c ')) == [literal_bytes('a'), literal_bytes('b'),
		literal_bytes('c')]
	assert fields([]u8{}) == [][]u8{}
	assert fields(literal_bytes('   ')) == [][]u8{}
}

fn test_fields_is_ascii_only() {
	// 0x85 and 0xA0 are treated as whitespace by u8.is_space, but they occur
	// inside UTF-8 sequences: splitting on them would break a rune apart.
	nbsp := [u8(`a`), 0xc2, 0xa0, u8(`b`)]
	assert fields(nbsp) == [nbsp]
	line_sep := [u8(`a`), 0xe2, 0x80, 0xa8, u8(`b`)]
	assert fields(line_sep) == [line_sep]
	// Every ASCII whitespace byte still separates.
	ws := [u8(`a`), 0x0b, u8(`b`), 0x0c, u8(`c`), `\r`, `\n`, u8(`d`)]
	assert fields(ws) == [literal_bytes('a'), literal_bytes('b'), literal_bytes('c'),
		literal_bytes('d')]
}

fn test_split_after() {
	parts := split_after(literal_bytes('a,b,'), literal_bytes(','))
	assert parts.len == 2
}

fn test_split_after_adjacent_separators_and_final_fragment() {
	assert split_after(literal_bytes('::::ab'), literal_bytes('::')) == [
		literal_bytes('::'),
		literal_bytes('::'),
		literal_bytes('ab'),
	]
	assert split_after(literal_bytes('ab'), []u8{}) == [literal_bytes('ab')]
	assert split_after([]u8{}, literal_bytes(',')).len == 0
}
