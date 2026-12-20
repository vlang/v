module builtin

// *****************************************************************************
// * [ rpad Tests ]
// *****************************************************************************
fn test_rpad_basic() {
	assert 'abc'.rpad('x', 3) == 'abcxxx'
	assert 'abc'.rpad('x', 1) == 'abcx'
	assert 'abc'.rpad('ab', 2) == 'abcabab'
	assert 'abc'.rpad('123', 3) == 'abc123123123'
}

fn test_rpad_empty_strings() {
	assert ''.rpad('x', 3) == 'xxx'
	assert ''.rpad('ab', 2) == 'abab'
	assert 'abc'.rpad('', 3) == 'abc'
	assert ''.rpad('', 3) == ''
}

fn test_rpad_whitespace() {
	assert 'abc'.rpad(' ', 3) == 'abc   '
	assert 'abc'.rpad('\t', 2) == 'abc\t\t'
	assert 'abc'.rpad('\n', 2) == 'abc\n\n'
}

fn test_rpad_unicode() {
	assert 'abc'.rpad('é', 2) == 'abcéé'
	assert 'abc'.rpad('🔥', 2) == 'abc🔥🔥'
	assert '你好'.rpad('界', 2) == '你好界界'
	assert '🌍'.rpad('🚀', 3) == '🌍🚀🚀🚀'
}

fn test_rpad_nonpositive_times() {
	for times in [0, -1, -100] {
		assert 'abc'.rpad('x', times) == 'abc'
		assert 'abc'.rpad('ab', times) == 'abc'
		assert ''.rpad('x', times) == ''
		assert 'abc'.rpad('', times) == 'abc'
		assert ''.rpad('', times) == ''
	}
}

fn test_rpad_large() {
	result := 'abc'.rpad('x', 10000)

	assert result.len == 10003
	assert result.starts_with('abc')
	assert result.ends_with('xxxxx')
}

// *****************************************************************************
// * [ lpad Tests ]
// *****************************************************************************
fn test_lpad_basic() {
	assert 'abc'.lpad('x', 3) == 'xxxabc'
	assert 'abc'.lpad('x', 1) == 'xabc'
	assert 'abc'.lpad('ab', 2) == 'abababc'
	assert 'abc'.lpad('123', 3) == '123123123abc'
}

fn test_lpad_empty_strings() {
	assert ''.lpad('x', 3) == 'xxx'
	assert ''.lpad('ab', 2) == 'abab'
	assert 'abc'.lpad('', 3) == 'abc'
	assert ''.lpad('', 3) == ''
}

fn test_lpad_whitespace() {
	assert 'abc'.lpad(' ', 3) == '   abc'
	assert 'abc'.lpad('\t', 2) == '\t\tabc'
	assert 'abc'.lpad('\n', 2) == '\n\nabc'
}

fn test_lpad_unicode() {
	assert 'abc'.lpad('é', 2) == 'ééabc'
	assert 'abc'.lpad('🔥', 2) == '🔥🔥abc'
	assert '你好'.lpad('界', 2) == '界界你好'
	assert '🌍'.lpad('🚀', 3) == '🚀🚀🚀🌍'
}

fn test_lpad_nonpositive_times() {
	for times in [0, -1, -100] {
		assert 'abc'.lpad('x', times) == 'abc'
		assert 'abc'.lpad('ab', times) == 'abc'
		assert ''.lpad('x', times) == ''
		assert 'abc'.lpad('', times) == 'abc'
		assert ''.lpad('', times) == ''
	}
}

fn test_lpad_large() {
	result := 'abc'.lpad('x', 10000)

	assert result.len == 10003
	assert result.starts_with('xxxxx')
	assert result.ends_with('abc')
}

// *****************************************************************************
// * [ rfill Tests ]
// *****************************************************************************
fn test_rfill_basic() {
	assert 'abc'.rfill(`x`, 6) == 'abcxxx'
	assert 'abc'.rfill(`x`, 4) == 'abcx'
	assert 'abc'.rfill(`0`, 8) == 'abc00000'
	assert 'a'.rfill(`-`, 5) == 'a----'
}

fn test_rfill_exact_length() {
	assert 'abc'.rfill(`x`, 3) == 'abc'
	assert 'hello'.rfill(`x`, 5) == 'hello'
	assert '🔥'.rfill(`x`, 1) == '🔥'
}

fn test_rfill_already_longer() {
	assert 'abcdef'.rfill(`x`, 3) == 'abcdef'
	assert 'abcdef'.rfill(`x`, 1) == 'abcdef'
	assert '你好世界'.rfill(`x`, 2) == '你好世界'
}

fn test_rfill_empty_string() {
	assert ''.rfill(`x`, 1) == 'x'
	assert ''.rfill(`x`, 5) == 'xxxxx'
	assert ''.rfill(`🔥`, 3) == '🔥🔥🔥'
}

fn test_rfill_unicode() {
	assert 'é'.rfill(`x`, 3) == 'éxx'
	assert '你好'.rfill(`界`, 4) == '你好界界'
	assert '🔥'.rfill(`🚀`, 3) == '🔥🚀🚀'
	assert '🌍🚀'.rfill(`⭐`, 4) == '🌍🚀⭐⭐'
}

fn test_rfill_whitespace() {
	assert 'abc'.rfill(` `, 6) == 'abc   '
	assert 'abc'.rfill(`\t`, 5) == 'abc\t\t'
	assert 'abc'.rfill(`\n`, 5) == 'abc\n\n'
}

fn test_rfill_nonpositive_max_len() {
	for target_len in [0, -1, -100] {
		assert 'abc'.rfill(`x`, target_len) == 'abc'
		assert 'abc'.rfill(`0`, target_len) == 'abc'
		assert ''.rfill(`x`, target_len) == ''
		assert 'abc'.rfill(`🔥`, target_len) == 'abc'
		assert ''.rfill(`🔥`, target_len) == ''
	}
}

fn test_rfill_large() {
	result := 'abc'.rfill(`x`, 10000)

	assert result.len == 10000
	assert result.starts_with('abc')
	assert result.ends_with('xxxxx')
}

fn test_rfill_unicode_length() {
	result := '🔥'.rfill(`🚀`, 10)

	assert result.runes().len == 10
	assert result == '🔥' + '🚀'.repeat(9)
}

// *****************************************************************************
// * [ lfill Tests ]
// *****************************************************************************
fn test_lfill_basic() {
	assert 'abc'.lfill(`x`, 6) == 'xxxabc'
	assert 'abc'.lfill(`x`, 4) == 'xabc'
	assert 'abc'.lfill(`0`, 8) == '00000abc'
	assert 'a'.lfill(`-`, 5) == '----a'
}

fn test_lfill_exact_length() {
	assert 'abc'.lfill(`x`, 3) == 'abc'
	assert 'hello'.lfill(`x`, 5) == 'hello'
	assert '🔥'.lfill(`x`, 1) == '🔥'
}

fn test_lfill_already_longer() {
	assert 'abcdef'.lfill(`x`, 3) == 'abcdef'
	assert 'abcdef'.lfill(`x`, 1) == 'abcdef'
	assert '你好世界'.lfill(`x`, 2) == '你好世界'
}

fn test_lfill_empty_string() {
	assert ''.lfill(`x`, 1) == 'x'
	assert ''.lfill(`x`, 5) == 'xxxxx'
	assert ''.lfill(`🔥`, 3) == '🔥🔥🔥'
}

fn test_lfill_unicode() {
	assert 'é'.lfill(`x`, 3) == 'xxé'
	assert '你好'.lfill(`界`, 4) == '界界你好'
	assert '🔥'.lfill(`🚀`, 3) == '🚀🚀🔥'
	assert '🌍🚀'.lfill(`⭐`, 4) == '⭐⭐🌍🚀'
}

fn test_lfill_whitespace() {
	assert 'abc'.lfill(` `, 6) == '   abc'
	assert 'abc'.lfill(`\t`, 5) == '\t\tabc'
	assert 'abc'.lfill(`\n`, 5) == '\n\nabc'
}

fn test_lfill_nonpositive_max_len() {
	for target_len in [0, -1, -100] {
		assert 'abc'.lfill(`x`, target_len) == 'abc'
		assert 'abc'.lfill(`0`, target_len) == 'abc'
		assert ''.lfill(`x`, target_len) == ''
		assert 'abc'.lfill(`🔥`, target_len) == 'abc'
		assert ''.lfill(`🔥`, target_len) == ''
	}
}

fn test_lfill_large() {
	result := 'abc'.lfill(`x`, 10000)

	assert result.len == 10000
	assert result.starts_with('xxxxx')
	assert result.ends_with('abc')
}

fn test_lfill_unicode_length() {
	result := '🔥'.lfill(`🚀`, 10)

	assert result.runes().len == 10
	assert result == '🚀'.repeat(9) + '🔥'
}

// *****************************************************************************
// * [ Cross-Function Tests ]
// *****************************************************************************
fn test_padding_does_not_modify_original() {
	original := 'hello'

	_ := original.rpad('x', 3)
	_ := original.lpad('x', 3)
	_ := original.rfill(`x`, 10)
	_ := original.lfill(`x`, 10)

	assert original == 'hello'
}

fn test_padding_symmetry() {
	assert 'abc'.rpad('x', 3) == 'abcxxx'
	assert 'abc'.lpad('x', 3) == 'xxxabc'

	assert 'abc'.rfill(`x`, 6) == 'abcxxx'
	assert 'abc'.lfill(`x`, 6) == 'xxxabc'
}

fn test_fill_output_length() {
	for length in 1 .. 101 {
		right := 'abc'.rfill(`x`, length)
		left := 'abc'.lfill(`x`, length)

		expected := if length > 3 { length } else { 3 }

		assert right.runes().len == expected
		assert left.runes().len == expected
	}
}

fn test_pad_output_length() {
	for times in 1 .. 101 {
		right := 'abc'.rpad('xy', times)
		left := 'abc'.lpad('xy', times)

		assert right.len == 3 + 2 * times
		assert left.len == 3 + 2 * times
	}
}

fn test_chained_operations() {
	right := 'abc'.rpad('x', 2)
	result := right.lpad('y', 2)
	assert result == 'yyabcxx'

	left := 'abc'.lfill(`0`, 5)
	filled := left.rfill(`x`, 8)
	assert filled == '00abcxxx'
}

fn test_chained_operations_in_one() {
	padded := 'abc'.rpad('x', 2).lpad('y', 2)
	assert padded == 'yyabcxx'

	filled := 'abc'.lfill(`0`, 5).rfill(`x`, 8)
	assert filled == '00abcxxx'
}

fn test_small_string_joins_copy_empty_utf8_and_embedded_nul_parts() {
	cases := [
		['', ''],
		['a', 'b'],
		['a', ''],
		['', 'b'],
		['ab\x00', '\x00cd'],
		['é', '水'],
		['', '', ''],
		['a', '', 'c'],
		['', 'b', 'c'],
		['a', 'b', ''],
		['ab\x00', '\x00', 'cd'],
		['é', '水', '🙂'],
	]
	expected := ['', 'ab', 'a', 'b', 'ab\x00\x00cd', 'é水', '', 'ac', 'bc', 'ab', 'ab\x00\x00cd',
		'é水🙂']
	for i, parts in cases {
		joined := unsafe { string_plus_many(parts.len, &parts[0]) }
		assert joined == expected[i]
		assert unsafe { joined.str[joined.len] } == 0
	}
}

fn test_small_string_joins_own_their_buffer() {
	mut bytes := 'abcdef'.bytes()
	left := unsafe { tos(bytes.data, 2) }
	right := unsafe { tos(&bytes[2], 4) }
	mut parts := [left, right]
	two := unsafe { string_plus_many(parts.len, &parts[0]) }
	parts.insert(1, ':')
	three := unsafe { string_plus_many(parts.len, &parts[0]) }
	bytes[0] = `X`
	bytes[5] = `Y`
	assert two == 'abcdef'
	assert three == 'ab:cdef'
	assert unsafe { two.str[two.len] } == 0
	assert unsafe { three.str[three.len] } == 0
}

fn test_byte_search_respects_unaligned_string_boundaries() {
	bytes := []u8{len: 320, init: u8(index)}
	for start in [0, 1, 3, 7, 15, 31] {
		mut first_indexes := [256]int{init: -1}
		mut last_indexes := [256]int{init: -1}
		// Sizes increase, so only new bytes can change the reference indexes.
		mut scanned := 0
		for size in [0, 1, 2, 7, 15, 16, 17, 31, 32, 33, 63, 64, 65, 127, 128, 129, 255, 256, 257] {
			view := unsafe { tos(&bytes[start], size) }
			for i in scanned .. size {
				byte := bytes[start + i]
				if first_indexes[byte] < 0 {
					first_indexes[byte] = i
				}
				last_indexes[byte] = i
			}
			scanned = size
			for byte in 0 .. 256 {
				first := first_indexes[byte]
				last := last_indexes[byte]
				// The first 256 bytes contain each needle at its own index.
				needle := unsafe { tos(&bytes[byte], 1) }
				assert view.index_u8(u8(byte)) == first
				assert view.contains_u8(u8(byte)) == (first >= 0)
				assert view.index_(needle) == first
				assert view.contains(needle) == (first >= 0)
				assert view.index_last_(needle) == last
				assert view.last_index_u8(u8(byte)) == last
			}
		}
	}
}

@[inline]
fn byte_search_reference_matches_at(s string, needle string, start int) bool {
	for i in 0 .. needle.len {
		if s[start + i] != needle[i] {
			return false
		}
	}
	return true
}

fn byte_search_reference_after(view string, needle string, offset int, first int, last int) int {
	from := if offset < 0 { 0 } else { offset }
	if from >= view.len || from > last { return -1 }
	if first >= from { return first }
	for i in from .. last {
		if byte_search_reference_matches_at(view, needle, i) { return i }
	}
	return last
}

fn test_short_needle_search_handles_repeated_prefixes_and_nuls() {
	for text in ['', 'a', 'aaaaaaaaaaaaaaaaaaaaaaaaab', 'prefix.typeof(value).suffix', '\x00a\x00b\x00a\x00b\x00c',
		'ababaabababaabababaabababac'] {
		for needle in ['', 'a', 'b', 'c', '\x00', '\x00a', 'a\x00b', 'ab', 'aba', 'ababac', 'aaab',
			'aaaaaaaaaaaaaaaaab', 'typeof(', '.suffix', 'missing'] {
			for start in 0 .. text.len + 1 {
				mut expected := -1
				mut last := -1
				for end in start .. text.len + 1 {
					view := unsafe { tos(text.str + start, end - start) }
					// Extending the view by one byte adds only one possible match.
					at := view.len - needle.len
					if at >= 0 && byte_search_reference_matches_at(view, needle, at) {
						if expected < 0 { expected = at }
						last = at
					}
					assert view.index_(needle) == expected
					assert view.contains(needle) == (expected >= 0)
					assert view.starts_with(needle) == (expected == 0)
					assert view.ends_with(needle) == (at >= 0 && last == at)
					assert view.index_last_(needle) == last
					for offset in [-1, 0, view.len / 2, view.len, view.len + 1]! {
						after := byte_search_reference_after(view, needle, offset, expected, last)
						assert view.index_after_(needle, offset) == after
						assert (view.index_after(needle, offset) or { -1 }) == after
					}
				}
			}
		}
	}
}

fn test_short_needle_search_respects_borrowed_match_boundaries() {
	for size in 2 .. 17 {
		mut needle_bytes := []u8{len: size, init: u8(index % 3)}
		needle := needle_bytes.bytestr()
		for start in 0 .. 20 {
			mut bytes := []u8{len: start + size + 20, init: 0xff}
			copy(mut bytes[start..], needle_bytes)
			// The 0xff padding makes the inserted needle the only full match.
			match_end := start + size
			for end in start .. bytes.len + 1 {
				view := unsafe { tos(bytes.data, end) }
				expected := if end >= match_end { start } else { -1 }
				assert view.index_(needle) == expected
			}
		}
	}
}

fn test_byte_search_handles_adjacent_borrows_and_repeated_bytes() {
	for needle in [u8(0), 1, 0x7f, 0x80, 0xff]! {
		mut bytes := [96]u8{init: needle ^ 1}
		for offset in 0 .. bytes.len {
			bytes[offset] = needle
			for start in 0 .. offset + 1 {
				for end in offset + 1 .. bytes.len + 1 {
					view := unsafe { tos(&bytes[start], end - start) }
					assert view.index_u8(needle) == offset - start
					assert view.last_index_u8(needle) == offset - start
				}
			}
			bytes[offset] = needle ^ 1
		}
	}
}

fn test_byte_contains_checks_every_short_match_position() {
	for byte in [u8(0), 1, 0x7f, 0x80, 0xfe, 0xff]! {
		filler := byte ^ 1
		mut bytes := []u8{len: 31 + 33 + 32, init: filler}
		for size in 1 .. 34 {
			for start in [0, 1, 3, 7, 15, 31] {
				view := unsafe { tos(&bytes[start], size) }
				assert !view.contains_u8(byte)
				for position in 0 .. size {
					bytes[start + position] = byte
					assert view.contains_u8(byte)
					bytes[start + position] = filler
				}
				bytes[start + size] = byte
				assert !view.contains_u8(byte)
				if start > 0 {
					bytes[start - 1] = byte
					assert !view.contains_u8(byte)
					bytes[start - 1] = filler
				}
				bytes[start + size] = filler
			}
		}
	}
}

fn test_pair_search_respects_every_short_window_and_borrowed_boundary() {
	for first in [u8(0), 1, 0x7f, 0x80, 0xfe, 0xff]! {
		filler := first ^ 1
		mut bytes := []u8{len: 7 + 34 + 2, init: filler}
		for second in [u8(0), 1, 0x7f, 0x80, 0xfe, 0xff]! {
			needle_bytes := [first, second]!
			needle := unsafe { tos(&needle_bytes[0], 2) }
			for start in 0 .. 8 {
				for size in 0 .. 35 {
					view := unsafe { tos(&bytes[start], size) }
					// A match starts at first, which differs from the filler.
					assert view.index_(needle) == -1
					for at in 0 .. size - 1 {
						bytes[start + at] = first
						bytes[start + at + 1] = second
						assert view.index_(needle) == at
						assert view.contains(needle)
						bytes[start + at] = filler
						bytes[start + at + 1] = filler
					}
					// A pair straddling the end must not become an in-span match.
					if size > 0 { bytes[start + size - 1] = first }
					bytes[start + size] = second
					assert view.index_(needle) == -1
					if size > 0 { bytes[start + size - 1] = filler }
					bytes[start + size] = filler
				}
			}
		}
	}
}

fn test_pair_search_rejects_adjacent_mask_borrows() {
	for first in 0 .. 256 {
		for second in 0 .. 256 {
			needle_bytes := [u8(first), u8(second)]!
			needle := unsafe { tos(&needle_bytes[0], 2) }
			mut bytes := [32]u8{init: if index & 1 == 0 { u8(first) } else { u8(second) ^ 1 }}
			view := unsafe { tos(&bytes[0], bytes.len) }
			// At even offsets the second byte is second ^ 1. An odd match
			// would require first to equal both second and second ^ 1.
			assert view.index_(needle) == -1
			bytes[30] = u8(first)
			bytes[31] = u8(second)
			assert view.index_(needle) == 30
		}
	}
}

fn test_short_byte_comparisons_are_bounded_and_accept_every_alignment() {
	for size in 0 .. 42 {
		for offset in 0 .. 17 {
			left := []u8{len: offset + size + 1, init: u8(index * 73)}
			mut right := left.clone()
			a := unsafe { &u8(left.data) + offset }
			b := unsafe { &u8(right.data) + offset }
			assert string_bytes_equal(a, b, size)
			for i in 0 .. size {
				right[offset + i] ^= 0x80
				assert !string_bytes_equal(a, b, size), 'size=${size}, offset=${offset}, byte=${i}'
				right[offset + i] ^= 0x80
			}
			// The byte immediately after a borrowed view is outside the comparison.
			right[offset + size] ^= 0x80
			assert string_bytes_equal(a, b, size)
		}
	}
}
