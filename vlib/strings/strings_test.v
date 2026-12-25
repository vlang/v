import strings { center, contains_rune, count_rune, cut, cut_last, cut_prefix, cut_suffix, equal_fold, fields_func, indent, index_rune, last_index_any, last_index_rune, pad_left, pad_right, split_after, to_valid_utf8, zfill }

fn test_repeat() {
	assert strings.repeat(`x`, 10) == 'xxxxxxxxxx'
	assert strings.repeat(`a`, 1) == 'a'
	assert strings.repeat(`a`, 0) == ''
}

fn test_repeat_string() {
	assert strings.repeat_string('abc', 3) == 'abcabcabc'
	assert strings.repeat_string('abc', 1) == 'abc'
	assert strings.repeat_string('abc', 0) == ''
	assert strings.repeat_string('', 200) == ''
}

const test_rune_and_byte = [
	'xxx[ok1]xxx',
	'xxx[[ok2]okok]',
	'xxx[ok3[[[ok]okok]]]',
	'yyy[ok4]',
	'[]',
	']',
	'[',
	'yyy[ok5][]zzz',
	'yyy[xxx',
	'xxx[xxx
	xxx]',
]

const test_strings = [
	'xxx/*ok1*/xxx',
	'xxx/*/*ok2*/okok*/',
	'xxx/*ok3/*/*/*ok*/okok*/*/*/',
	'yyy/*ok4*/',
	'/**/',
	'*/',
	'/*',
	'yyy/*ok5*//**/zzz',
	'yyy/*xxx',
	'xxx/*xxx
	xxx*/xxx',
]

const expected_rune_and_byte_outputs = [
	'ok1',
	'[ok2]okok',
	'ok3[[[ok]okok]]',
	'ok4',
	'',
	'',
	'',
	'ok5',
	'',
	'xxx
	xxx',
]

const expected_string_outputs = [
	'ok1',
	'/*ok2*/okok',
	'ok3/*/*/*ok*/okok*/*/',
	'ok4',
	'',
	'',
	'',
	'ok5',
	'',
	'xxx
	xxx',
]

fn test_find_between_pair_family() {
	assert strings.find_between_pair_rune('xx♡ok❦yy', `♡`, `❦`) == 'ok'
	assert strings.find_between_pair_u8('xx{ok}yy', `{`, `}`) == 'ok'
	assert strings.find_between_pair_string('xx/*ok*/yy', '/*', '*/') == 'ok'
	assert strings.find_between_pair_u8('xx{ok}yy', `{`, `}`) == 'ok'
	assert strings.find_between_pair_string('xxxxokyyyy', 'xxx', 'yyy') == 'xok'

	for i, tstr in test_rune_and_byte {
		expected := expected_rune_and_byte_outputs[i]
		assert strings.find_between_pair_rune(tstr, `[`, `]`) == expected
		assert strings.find_between_pair_u8(tstr, `[`, `]`) == expected
	}

	for i, tstr in test_strings {
		assert strings.find_between_pair_string(tstr, '/*', '*/') == expected_string_outputs[i]
	}
}

fn test_find_between_pair_string_with_empty_markers() {
	assert strings.find_between_pair_string('abc', '', '!') == ''
	assert strings.find_between_pair_string('[[value', '[', '') == ''
	assert strings.find_between_pair_string('abc', '', '') == ''
}

fn test_split_capital() {
	assert strings.split_capital('') == []
	assert strings.split_capital('abc') == ['abc']
	assert strings.split_capital('X') == ['X']
	assert strings.split_capital('XX') == ['X', 'X']
	assert strings.split_capital('XYZ') == ['X', 'Y', 'Z']
	assert strings.split_capital('JohnWilliams') == ['John', 'Williams']
	assert strings.split_capital('JDStar') == ['J', 'D', 'Star']
	assert strings.split_capital('cpDumpRotarySpring') == ['cp', 'Dump', 'Rotary', 'Spring']
}

fn test_builder_byte_at_reads_the_buffer_at_an_index() {
	mut b := strings.new_builder(0)
	b.write_string('hello world')
	assert b.len == 11
	assert b.byte_at(0) == `h`
	assert b.byte_at(4) == `o`
	assert b.byte_at(b.len - 1) == `d`
	// The buffer is only a byte array, so an index past the end panics rather
	// than returning a zero byte.
}

fn test_builder_spart_returns_a_slice_of_the_buffer() {
	mut b := strings.new_builder(0)
	b.write_string('hello world')
	assert b.spart(0, 5) == 'hello'
	assert b.spart(6, 5) == 'world'
	assert b.spart(11, 0) == ''
}

fn test_builder_last_n_returns_the_trailing_bytes() {
	mut b := strings.new_builder(0)
	b.write_string('hello world')
	assert b.last_n(11) == 'hello world'
	assert b.last_n(5) == 'world'
	assert b.last_n(0) == ''
	// Asking for more than the buffer holds yields nothing, not a panic.
	assert b.last_n(99) == ''
}

fn test_builder_after_returns_the_bytes_from_a_position() {
	mut b := strings.new_builder(0)
	b.write_string('hello world')
	assert b.after(0) == 'hello world'
	assert b.after(6) == 'world'
	// A position at or past the end of the buffer yields nothing.
	assert b.after(11) == ''
	assert b.after(99) == ''
}

fn test_builder_write_string2_appends_both_arguments_in_order() {
	mut b := strings.new_builder(0)
	b.write_string('|')
	b.write_string2('left', 'right')
	assert b.str() == '|leftright'
}

fn test_builder_write_string2_skips_empty_arguments() {
	mut b := strings.new_builder(0)
	b.write_string2('', 'only-second')
	b.write_string2('only-first', '')
	assert b.str() == 'only-secondonly-first'
}

fn test_builder_go_back_discards_the_last_bytes() {
	mut b := strings.new_builder(0)
	b.write_string('abcdef')
	b.go_back(2)
	assert b.len == 4
	assert b.str() == 'abcd'
	// str() leaves the builder empty, so it can be filled again from scratch.
	b.write_string('again')
	assert b.str() == 'again'
}

fn test_builder_go_back_can_discard_the_whole_buffer() {
	mut b := strings.new_builder(0)
	b.write_string('abcd')
	b.go_back(b.len)
	assert b.len == 0
	b.write_string('xy')
	assert b.str() == 'xy'
}

fn test_builder_go_back_to_resets_the_buffer_to_a_position() {
	mut b := strings.new_builder(0)
	b.write_string('abcdef')
	b.go_back_to(3)
	assert b.len == 3
	assert b.str() == 'abc'

	mut c := strings.new_builder(0)
	c.write_string('abcdef')
	c.go_back_to(0)
	assert c.len == 0
	assert c.str() == ''
}

fn test_builder_writeln2_terminates_both_arguments_with_a_newline() {
	mut b := strings.new_builder(0)
	b.writeln2('one', 'two')
	assert b.str() == 'one\ntwo\n'
}

fn test_builder_write_byte_appends_a_single_byte() {
	mut b := strings.new_builder(0)
	b.write_string('xyz')
	b.write_byte(`!`)
	// byte_at must be read before str(), which empties the builder.
	assert b.byte_at(3) == `!`
	assert b.str() == 'xyz!'
}

fn test_builder_write_ptr_appends_a_byte_range() {
	mut b := strings.new_builder(0)
	b.write_string('>>')
	payload := 'raw bytes'
	unsafe {
		// write_ptr takes a pointer, so the call needs `unsafe`; the block is
		// kept to just this one call.
		b.write_ptr(payload.str, payload.len)
	}
	// A zero length is a no-op, including for a nil pointer.
	unsafe {
		b.write_ptr(unsafe { nil }, 0)
	}
	assert b.len == '>>'.len + payload.len
	assert b.str() == '>>raw bytes'
}

fn test_builder_reuse_as_plain_u8_array_takes_over_the_buffer() {
	mut b := strings.new_builder(0)
	b.write_string('abcd')
	arr := unsafe { b.reuse_as_plain_u8_array() }
	assert arr.len == 4
	assert arr[0] == `a`
	assert arr[3] == `d`
	// The array now owns the buffer the builder allocated, so it has to be
	// released by the caller.
	unsafe {
		arr.free()
	}
}

const append_initial_capacities = [0, 4096]!
const append_copy_sizes = [0, 1, 2, 3, 4, 7, 8, 15, 16, 31, 32, 63, 64, 65]!

fn test_builder_append_copy_boundaries() {
	mut expected_len := 0
	for size in append_copy_sizes {
		expected_len += 2 * size
	}
	for initial_cap in append_initial_capacities {
		mut b := strings.new_builder(initial_cap)
		mut expected := []u8{cap: expected_len}
		for size in append_copy_sizes {
			payload := []u8{len: size, init: u8(index)}
			b.write_string(payload.bytestr())
			expected << payload
			unsafe { b.write_ptr(payload.data, payload.len) }
			expected << payload
		}
		assert b.str().bytes() == expected
	}
}

fn test_builder_append_exact_capacity_then_grows() {
	mut b := strings.new_builder(6)
	b.write_string('abc')
	unsafe { b.write_ptr(c'def', 3) }
	assert b.len == 6
	assert b.cap == 6
	b.write_string('g')
	assert b.cap >= 7
	assert b.str() == 'abcdefg'
}

const self_append_capacities = [6, 7, 32]!

fn test_builder_append_borrows_own_buffer() {
	for initial_cap in self_append_capacities {
		mut b := strings.new_builder(initial_cap)
		b.write_string('abcdef')
		assert b.cap == initial_cap
		unsafe {
			data := &u8(b.data)
			// Append the full buffer directly as bytes. With a spare byte,
			// exercise write_string with a terminated view of the same storage.
			if b.len == b.cap {
				b.write_ptr(data, b.len)
			} else {
				data[b.len] = 0
				b.write_string(tos(data, b.len))
			}
		}
		assert b.len == 12
		b.ensure_cap(32)
		unsafe { b.write_ptr(&u8(b.data) + 2, 4) }
		assert b.str() == 'abcdefabcdefcdef'
	}
}

fn test_builder_append_overlapping_unused_capacity() {
	mut b := strings.new_builder(32)
	b.write_string('abcdefgh')
	// The source still points into initialized storage after reducing the live length.
	unsafe { b.len = 3 }
	unsafe { b.write_ptr(&u8(b.data) + 1, 5) }
	assert b.str() == 'abcbcdef'
}

fn test_builder_append_detaches_a_slice() {
	for use_ptr in [false, true] {
		mut backing := 'abcdef'.bytes()
		mut b := strings.Builder(backing[1..5])
		// A slice with spare capacity must detach before an append writes to shared storage.
		unsafe { b.len = 2 }
		if use_ptr {
			unsafe { b.write_ptr(c'XY', 2) }
		} else {
			b.write_string('XY')
		}
		assert backing.bytestr() == 'abcdef'
		assert b.str() == 'bcXY'
	}
}

fn test_builder_append_ignores_empty_or_nil_input() {
	mut b := strings.new_builder(8)
	b.write_string('a')
	b.write_string('')
	unsafe {
		b.write_ptr(nil, 0)
		b.write_ptr(nil, 3)
		b.write_ptr(c'skip', -1)
	}
	assert b.str() == 'a'
}

// The truncating methods of strings.Builder clamp an out of range argument to the buffer.
// They should never read outside of it, and they should never leave it with a negative length.

struct CutCase {
	arg  int
	cut  string // what the call should return
	rest string // what should remain in the builder
}

struct PartCase {
	start int
	n     int
	res   string
}

fn new_abcde() strings.Builder {
	mut b := strings.new_builder(8)
	b.write_string('abcde')
	return b
}

// check_rest asserts that the builder contains `rest`, and that it is still usable.
fn check_rest(mut b strings.Builder, rest string) {
	assert b.len == rest.len
	assert b.after(0) == rest
	b.write_string('XY')
	assert b.len == rest.len + 2
	assert b.str() == rest + 'XY'
	assert b.len == 0
	b.write_string('again')
	assert b.str() == 'again'
}

fn test_go_back() {
	cases := [
		CutCase{0, '', 'abcde'},
		CutCase{1, '', 'abcd'},
		CutCase{4, '', 'a'},
		CutCase{5, '', ''}, // exactly the length of the buffer
		CutCase{6, '', ''}, // one past it
		CutCase{99, '', ''},
		CutCase{max_int, '', ''},
		CutCase{-1, '', 'abcde'},
		CutCase{-99, '', 'abcde'},
		CutCase{min_int, '', 'abcde'},
	]!
	for c in cases {
		mut b := new_abcde()
		b.go_back(c.arg)
		assert b.len == c.rest.len, 'go_back(${c.arg})'
		check_rest(mut b, c.rest)
	}
}

fn test_builder_cut_last() {
	cases := [
		CutCase{0, '', 'abcde'},
		CutCase{2, 'de', 'abc'},
		CutCase{4, 'bcde', 'a'},
		CutCase{5, 'abcde', ''}, // exactly the length of the buffer
		CutCase{6, 'abcde', ''}, // one past it
		CutCase{99, 'abcde', ''},
		CutCase{max_int, 'abcde', ''},
		CutCase{-1, '', 'abcde'},
		CutCase{-99, '', 'abcde'},
		CutCase{min_int, '', 'abcde'},
	]!
	for c in cases {
		mut b := new_abcde()
		cut := b.cut_last(c.arg)
		assert cut.len == c.cut.len, 'cut_last(${c.arg})'
		assert cut == c.cut, 'cut_last(${c.arg})'
		assert b.len == c.rest.len, 'cut_last(${c.arg})'
		check_rest(mut b, c.rest)
	}
}

fn test_cut_to() {
	cases := [
		CutCase{0, 'abcde', ''},
		CutCase{3, 'de', 'abc'},
		CutCase{4, 'e', 'abcd'},
		CutCase{5, '', 'abcde'}, // exactly the length of the buffer
		CutCase{6, '', 'abcde'}, // one past it
		CutCase{99, '', 'abcde'},
		CutCase{max_int, '', 'abcde'},
		CutCase{-1, 'abcde', ''},
		CutCase{-99, 'abcde', ''},
		CutCase{min_int, 'abcde', ''},
	]!
	for c in cases {
		mut b := new_abcde()
		cut := b.cut_to(c.arg)
		assert cut.len == c.cut.len, 'cut_to(${c.arg})'
		assert cut == c.cut, 'cut_to(${c.arg})'
		assert b.len == c.rest.len, 'cut_to(${c.arg})'
		check_rest(mut b, c.rest)
	}
}

fn test_go_back_to() {
	cases := [
		CutCase{0, '', ''},
		CutCase{3, '', 'abc'},
		CutCase{4, '', 'abcd'},
		CutCase{5, '', 'abcde'}, // exactly the length of the buffer
		CutCase{6, '', 'abcde'}, // one past it
		CutCase{99, '', 'abcde'},
		CutCase{max_int, '', 'abcde'},
		CutCase{-1, '', ''},
		CutCase{-99, '', ''},
		CutCase{min_int, '', ''},
	]!
	for c in cases {
		mut b := new_abcde()
		b.go_back_to(c.arg)
		assert b.len == c.rest.len, 'go_back_to(${c.arg})'
		check_rest(mut b, c.rest)
	}
}

fn test_spart() {
	cases := [
		// in range
		PartCase{0, 5, 'abcde'},
		PartCase{0, 1, 'a'},
		PartCase{1, 2, 'bc'},
		PartCase{4, 1, 'e'},
		// empty ranges
		PartCase{0, 0, ''},
		PartCase{3, 0, ''},
		PartCase{5, 0, ''},
		// the range ends after the end of the buffer
		PartCase{0, 6, 'abcde'},
		PartCase{0, 99, 'abcde'},
		PartCase{4, 2, 'e'},
		PartCase{3, 5, 'de'},
		PartCase{1, max_int, 'bcde'},
		// the range starts at the end of the buffer, or after it
		PartCase{5, 1, ''},
		PartCase{6, 1, ''},
		PartCase{99, 1, ''},
		PartCase{max_int, 1, ''},
		PartCase{max_int, max_int, ''},
		// the range starts before the start of the buffer
		PartCase{-1, 2, 'a'},
		PartCase{-1, 1, ''},
		PartCase{-3, 99, 'abcde'},
		PartCase{-2, 4, 'ab'},
		PartCase{-99, 5, ''},
		PartCase{min_int, max_int, ''},
		PartCase{min_int, 5, ''},
		// negative counts
		PartCase{0, -1, ''},
		PartCase{2, -1, ''},
		PartCase{5, -1, ''},
		PartCase{-1, -1, ''},
		PartCase{0, min_int, ''},
		PartCase{-1, min_int, ''},
	]!
	for c in cases {
		mut b := new_abcde()
		res := b.spart(c.start, c.n)
		assert res.len == c.res.len, 'spart(${c.start}, ${c.n})'
		assert res == c.res, 'spart(${c.start}, ${c.n})'
		// spart does not change the builder:
		check_rest(mut b, 'abcde')
	}
}

const empty_builder_offsets = [-1, 0, 1, 99]!

fn test_empty_builder() {
	mut b := strings.new_builder(0)
	for n in empty_builder_offsets {
		b.go_back(n)
		assert b.len == 0
		assert b.cut_last(n) == ''
		assert b.len == 0
		assert b.cut_to(n) == ''
		assert b.len == 0
		b.go_back_to(n)
		assert b.len == 0
		assert b.spart(n, 1) == ''
		assert b.spart(0, n) == ''
		assert b.len == 0
	}
	check_rest(mut b, '')
}

// last_n and after get their results from spart
fn test_last_n_and_after_with_a_negative_argument() {
	mut b := new_abcde()
	assert b.last_n(-1) == ''
	assert b.last_n(-99) == ''
	assert b.last_n(0) == ''
	assert b.last_n(2) == 'de'
	assert b.last_n(5) == 'abcde'
	assert b.after(-1) == 'abcde'
	assert b.after(-99) == 'abcde'
	assert b.after(0) == 'abcde'
	assert b.after(2) == 'cde'
	assert b.after(5) == ''
	check_rest(mut b, 'abcde')
}

// the example from https://github.com/vlang/v/issues/30044
fn test_issue_30044() {
	mut b := strings.new_builder(5)
	for i in 0 .. 5 {
		b.write_u8(u8(`a` + i))
	}
	assert b.cut_last(99) == 'abcde'
	assert b.len == 0
	mut d := strings.new_builder(5)
	for i in 0 .. 5 {
		d.write_u8(u8(`a` + i))
	}
	d.go_back(99)
	assert d.len == 0
	d.write_u8(`z`)
	assert d.len == 1
	assert d.str() == 'z'
	mut c := strings.new_builder(4)
	for i in 0 .. 4 {
		c.write_u8(u8(`a` + i))
	}
	assert c.spart(3, 5) == 'd'
	assert c.len == 4
}

// Preserve intentionally borrowed headers under autofree; the tests free them explicitly.
@[manualfree]
fn borrow_transfer_builder(mut target strings.Builder, source []u8) {
	unsafe { vmemcpy(&target, &source, int(sizeof(strings.Builder))) }
}

fn test_transfer_to_empty_target_exchanges_storage() {
	mut source := strings.new_builder(32)
	mut target := strings.new_builder(16)
	source.write_string('a\x00b')
	source_data := source.data
	target_data := target.data
	source.transfer_to(mut target)
	assert source.len == 0
	assert source.data == target_data
	assert source.cap == 16
	assert target.data == source_data
	assert target.cap == 32
	assert target.bytestr() == 'a\x00b'
	source.write_string('next')
	target.write_string('!')
	assert source.str() == 'next'
	assert target.str() == 'a\x00b!'
	unsafe {
		source.free()
		target.free()
	}
}

const transfer_target_capacities = [2, 128]!

fn test_transfer_appends_and_reuses_source_capacity() {
	for capacity in transfer_target_capacities {
		mut source := strings.new_builder(32)
		mut target := strings.new_builder(capacity)
		source.write_string('a\x00b')
		target.write_string('xy')
		source_data := source.data
		target_data := target.data
		source.transfer_to(mut target)
		assert source.len == 0
		assert source.data == source_data
		assert source.cap == 32
		if capacity == 128 {
			assert target.data == target_data
		}
		source.write_string('next')
		assert target.str() == 'xya\x00b'
		assert source.str() == 'next'
		unsafe {
			source.free()
			target.free()
		}
	}
}

const self_transfer_inputs = ['', 'hello']!

fn test_transfer_empty_source_and_self_leave_storage_unchanged() {
	mut source := strings.new_builder(32)
	mut target := strings.new_builder(16)
	source_data := source.data
	target_data := target.data
	for text in self_transfer_inputs {
		target.write_string(text)
		source.transfer_to(mut target)
		target.transfer_to(mut target)
		assert source.data == source_data
		assert source.cap == 32
		assert target.data == target_data
		assert target.cap == 16
		assert target.str() == text
	}
	unsafe {
		source.free()
		target.free()
	}
}

const offset_alias_capacities = [6, 64]!

// Keep the intentional aliases even when these tests run with autofree.
@[manualfree]
fn test_transfer_alias_with_offset_detaches_before_growth() {
	for capacity in offset_alias_capacities {
		mut target := strings.new_builder(capacity)
		target.write_string('abcdef')
		// Borrow the target header explicitly; drop also changes the data pointer.
		mut source := strings.new_builder(0)
		borrow_transfer_builder(mut source, target)
		source.drop(1)
		source.transfer_to(mut target)
		assert source.len == 0
		assert source.data != target.data
		assert target.flags.has(.noslices)
		source.write_string('new')
		assert target.str() == 'abcdefbcdef'
		assert source.str() == 'new'
		unsafe {
			source.free()
			target.free()
		}
	}
}

const transfer_slice_modes = [false, true]!

@[manualfree]
fn test_transfer_slice_aliases_preserve_other_views() {
	for source_is_slice in transfer_slice_modes {
		mut backing := 'abcdef'.bytes()
		mut source := strings.new_builder(0)
		mut target := strings.new_builder(0)
		// Keep both borrowed views even when compiling with autofree.
		borrow_transfer_builder(mut source, if source_is_slice { backing[1..4] } else { backing })
		borrow_transfer_builder(mut target, if source_is_slice { backing } else { backing[1..4] })
		source.transfer_to(mut target)
		assert source.len == 0
		assert target.bytestr() == if source_is_slice { 'abcdefbcd' } else { 'bcdabcdef' }
		source.write_string('new')
		assert backing.bytestr() == 'abcdef'
		unsafe {
			source.free()
			target.free()
			backing.free()
		}
	}
}

@[manualfree]
fn test_transfer_to_empty_slice_preserves_storage_metadata() {
	mut backing := 'other'.bytes()
	mut source := strings.new_builder(32)
	source.write_string('abcdef')
	mut target := strings.new_builder(0)
	// Borrow the empty slice header without autofree detaching it first.
	borrow_transfer_builder(mut target, backing[1..1])
	source_flags := source.flags
	target_flags := target.flags
	source.transfer_to(mut target)
	assert source.len == 0
	assert source.offset == 1
	assert source.flags == target_flags
	assert target.offset == 0
	assert target.flags == source_flags
	source.write_string('new')
	assert target.str() == 'abcdef'
	assert source.str() == 'new'
	unsafe {
		source.free()
		target.free()
		backing.free()
	}
}

@[manualfree]
fn test_transfer_to_empty_alias_does_not_reuse_shared_storage() {
	for use_slice in transfer_slice_modes {
		mut source := strings.new_builder(32)
		source.write_string('abcdef')
		mut target := strings.new_builder(0)
		// Borrow the source header or its empty slice, retaining shared storage.
		borrow_transfer_builder(mut target, if use_slice { source[1..1] } else { source })
		if !use_slice {
			target.clear()
		}
		source_data := source.data
		source.transfer_to(mut target)
		assert source.len == 0
		assert source.cap == 0
		assert target.data == source_data
		source.write_string('new')
		assert target.str() == 'abcdef'
		assert source.str() == 'new'
		unsafe {
			source.free()
			target.free()
		}
	}
}

// Preserve intentionally borrowed headers under autofree; the tests free them explicitly.
@[manualfree]
fn borrow_swap_builder(mut target strings.Builder, source []u8) {
	unsafe { vmemcpy(&target, &source, int(sizeof(strings.Builder))) }
}

// swap exchanges storage, so the content and the accumulated capacity travel
// with the buffer, in both directions and without copying any bytes.
fn test_swap_exchanges_content() {
	mut producer := strings.new_builder(16)
	mut consumer := strings.new_builder(4)
	producer.write_string('abcdef')
	consumer.write_string('xy')
	producer_cap := producer.cap
	consumer_cap := consumer.cap
	producer_data := producer.data
	consumer_data := consumer.data

	producer.swap(mut consumer)

	assert consumer.data == producer_data
	assert producer.data == consumer_data
	assert consumer.cap == producer_cap
	assert producer.cap == consumer_cap
	assert consumer.str() == 'abcdef'
	assert producer.str() == 'xy'
}

// A drained destination can take the whole pending buffer without allocating.
fn test_swap_into_empty_builder_is_free() {
	mut producer := strings.new_builder(1024)
	mut consumer := strings.new_builder(0)
	producer.write_string('pending output')
	assert consumer.cap == 0
	producer.swap(mut consumer)
	assert consumer.len == 14
	assert consumer.cap >= 1024
	assert producer.len == 0
}

// Both builders have to stay usable after the exchange, in either role.
fn test_swap_keeps_both_builders_usable() {
	mut a := strings.new_builder(8)
	mut b := strings.new_builder(8)
	a.write_string('alpha')
	b.write_string('bravo')
	a.swap(mut b)
	a.write_string('!')
	b.write_string('?')
	assert a.str() == 'bravo!'
	assert b.str() == 'alpha?'
}

// Swapping a builder with itself must be a no-op, not a double free.
fn test_swap_with_self() {
	mut sb := strings.new_builder(8)
	sb.write_string('abc')
	sb.swap(mut sb)
	assert sb.str() == 'abc'
	// Still usable, still owning a single buffer.
	sb.write_string('def')
	assert sb.str() == 'def'
}

// Repeated swaps must not leak or multiply capacity (alternating two queues).
fn test_swap_repeatedly_between_two_builders() {
	mut a := strings.new_builder(64)
	mut b := strings.new_builder(64)
	a_data := a.data
	b_data := b.data
	for i in 0 .. 100 {
		a.write_string('x')
		a.swap(mut b)
		assert a.data == if i % 2 == 0 { b_data } else { a_data }
		assert b.data == if i % 2 == 0 { a_data } else { b_data }
		assert a.cap == 64
		assert b.cap == 64
		assert b.len == 1
		assert b.str() == 'x'
	}
	assert a.len == 0
}

// Both allocations must still be independently freeable after the exchange.
fn test_swap_then_free() {
	mut a := strings.new_builder(32)
	mut b := strings.new_builder(32)
	a.write_string('one')
	b.write_string('two')
	a.swap(mut b)
	assert a.str() == 'two'
	unsafe { a.free() }
	unsafe { b.free() }
	assert a.len == 0
	assert b.len == 0
}

// swap must preserve the `.noslices` ownership flag, so growth after a swap
// still frees the old block instead of leaking it.
fn test_swap_keeps_noslices_flag() {
	mut a := strings.new_builder(4)
	mut b := strings.new_builder(4)
	a.write_string('1234567890') // forces at least one growth
	b.write_string('z') // a non-empty destination with its own block
	a.swap(mut b)
	assert b.data != unsafe { nil }
	// After the swap, `b` owns the grown block: it must keep growing and
	// freeing it (`.noslices`), and the content must be intact.
	b.write_string('abcdefghijklmnopqrstuvwxyz') // grows the swapped-in block
	assert b.str() == '1234567890abcdefghijklmnopqrstuvwxyz'
	a.write_string('1234567890')
	assert a.str() == 'z1234567890'
}

// Keep the intentional aliases even when this test runs with autofree.
@[manualfree]
fn test_swap_shared_prefix_exchanges_distinct_headers() {
	mut owner := strings.new_builder(32)
	owner.write_string('abcdef')
	mut prefix := strings.new_builder(0)
	borrow_swap_builder(mut prefix, owner[..2])
	owner_flags := owner.flags
	prefix_flags := prefix.flags
	assert owner.data == prefix.data
	assert owner_flags != prefix_flags
	owner.swap(mut prefix)
	assert owner.len == 2
	assert owner.cap == 2
	assert owner.flags == prefix_flags
	assert prefix.len == 6
	assert prefix.cap == 32
	assert prefix.flags == owner_flags
	assert owner.bytestr() == 'ab'
	assert prefix.bytestr() == 'abcdef'
	unsafe {
		owner.free()
		prefix.free()
	}
}

@[manualfree]
fn test_swap_preserves_offsets_and_slice_detachment() {
	mut backing := '012345'.bytes()
	mut a := strings.new_builder(32)
	a.write_string('abcdef')
	a.drop(2)
	mut b := strings.new_builder(0)
	// Borrow the slice header explicitly instead of acquiring an autofree copy.
	borrow_swap_builder(mut b, backing[1..4])
	a_data := a.data
	b_data := b.data
	a_flags := a.flags
	b_flags := b.flags
	a.swap(mut b)
	assert a.data == b_data
	assert a.offset == 1
	assert a.flags == b_flags
	assert b.data == a_data
	assert b.offset == 2
	assert b.flags == a_flags
	a.write_string('x')
	b.write_string('y')
	assert a.str() == '123x'
	assert b.str() == 'cdefy'
	assert backing.bytestr() == '012345'
	unsafe {
		a.free()
		b.free()
		backing.free()
	}
}

fn test_levenshtein_distance_percentage_empty_strings() {
	assert strings.levenshtein_distance_percentage('', '') == 100.0
	assert strings.levenshtein_distance_percentage('same', 'same') == 100.0
	assert strings.levenshtein_distance_percentage('', 'a') == 0.0
	assert strings.levenshtein_distance_percentage('a', '') == 0.0
	assert strings.levenshtein_distance_percentage('cats', 'hats') == 75.0
}

fn test_levenshtein_distance() {
	assert strings.levenshtein_distance('', '') == 0
	assert strings.levenshtein_distance('one', 'one') == 0
	assert strings.levenshtein_distance('', 'two') == 3
	assert strings.levenshtein_distance('three', '') == 5
	assert strings.levenshtein_distance('bananna', '') == 7
	assert strings.levenshtein_distance('cats', 'hats') == 1
	assert strings.levenshtein_distance('hugs', 'shrugs') == 2
	assert strings.levenshtein_distance('broom', 'shroom') == 2
	assert strings.levenshtein_distance('flomax', 'volmax') == 3
	assert strings.levenshtein_distance('ab', 'cd') == 2
}

fn test_hamming_distance() {
	assert strings.hamming_distance('', '') == 0
	assert strings.hamming_distance('one', 'one') == 0
	assert strings.hamming_distance('', 'two') == 3
	assert strings.hamming_distance('three', '') == 5
	assert strings.hamming_distance('bananna', '') == 7
	assert strings.hamming_distance('cats', 'hats') == 1
	assert strings.hamming_distance('hugs', 'shrugs') == 6
	assert strings.hamming_distance('broom', 'shroom') == 5
	assert strings.hamming_distance('flomax', 'volmax') == 3
	assert strings.hamming_distance('ab', 'cd') == 2
	// the word fast path counts 8 bytes at a time; check word boundaries and tails
	assert strings.hamming_distance('a'.repeat(240), 'b'.repeat(240)) == 240
	assert strings.hamming_distance('a'.repeat(241), 'b'.repeat(241)) == 241
	assert strings.hamming_distance('a'.repeat(481), 'b'.repeat(481)) == 481
	assert strings.hamming_distance('a'.repeat(481), 'a'.repeat(481)) == 0
	assert strings.hamming_distance('a'.repeat(300), 'a'.repeat(290)) == 10
	assert strings.hamming_distance('\xff'.repeat(300), '\x00'.repeat(300)) == 300
	mut flipped := 'a'.repeat(481).bytes()
	for i := 0; i < flipped.len; i += 20 {
		flipped[i] = `b`
	}
	assert strings.hamming_distance('a'.repeat(481), flipped.bytestr()) == 25
}

// Build one nine-byte string per byte value, including embedded NULs.
fn byte_variants_at(fill u8, pos int) []string {
	mut bytes := []u8{len: 9, init: fill}
	mut variants := []string{cap: 256}
	for value in 0 .. 256 {
		bytes[pos] = u8(value)
		variants << bytes.bytestr()
	}
	return variants
}

fn test_hamming_distance_every_byte_pair_in_a_word() {
	// Exercise the start, interior and end of an eight-byte word and its tail.
	for pos in [0, 3, 7, 8]! {
		left := byte_variants_at(`q`, pos)
		right := byte_variants_at(`q`, pos)
		for x, a in left {
			for y, b in right {
				want := if x == y { 0 } else { 1 }
				assert strings.hamming_distance(a, b) == want, '${x} ${y} ${pos}'
			}
		}
	}
}

fn test_hamming_similarity() {
	assert strings.hamming_similarity('', '') == 1.0
	assert strings.hamming_similarity('one', 'one') == 1.0
	assert strings.hamming_similarity('', 'two') == 0
	assert strings.hamming_similarity('three', '') == 0
	assert strings.hamming_similarity('bananna', '') == 0
	assert strings.hamming_similarity('cats', 'hats') == 0.75
	assert strings.hamming_similarity('hugs', 'shrugs') == 0
	assert strings.hamming_similarity('broom', 'shroom') == 0.1666666865348816
	assert strings.hamming_similarity('flomax', 'volmax') == 0.5
	assert strings.hamming_similarity('ab', 'cd') == 0
}

fn test_jaro_similarity() {
	assert strings.jaro_similarity('', '') == 1
	assert strings.jaro_similarity('one', 'one') == 1
	assert strings.jaro_similarity('', 'two') == 0
	assert strings.jaro_similarity('three', '') == 0
	assert strings.jaro_similarity('bananna', '') == 0
	assert strings.jaro_similarity('MARTHA', 'MARHTA') == 0.9444444444444445
	assert strings.jaro_similarity('DIXON', 'DICKSONX') == 0.7666666666666666
	assert strings.jaro_similarity('JELLYFISH', 'SMELLYFISH') == 0.8962962962962964
	assert strings.jaro_similarity('a', 'a') == 1
	assert strings.jaro_similarity('a', 'b') == 0
}

fn test_jaro_winkler_similarity() {
	assert strings.jaro_winkler_similarity('', '') == 1
	assert strings.jaro_winkler_similarity('one', 'one') == 1
	assert strings.jaro_winkler_similarity('', 'two') == 0
	assert strings.jaro_winkler_similarity('three', '') == 0
	assert strings.jaro_winkler_similarity('bananna', '') == 0
	assert strings.jaro_winkler_similarity('accomodate', 'accommodate') == 0.9818181818181818
	assert strings.jaro_winkler_similarity('accomodate', 'accompanist') == 0.8672727272727273
	assert strings.jaro_winkler_similarity('untill', 'huntsville') == 0.8666666666666667
	assert strings.jaro_winkler_similarity('wich', 'wichita') == 0.9142857142857143
	assert strings.jaro_winkler_similarity('a', 'a') == 1
}

fn test_jaro_winkler_similarity_counts_only_the_common_prefix() {
	// The prefix bonus stops at the first differing character.
	assert strings.jaro_winkler_similarity('xbcd', 'ybcd') == strings.jaro_similarity('xbcd',
		'ybcd')
	assert strings.jaro_winkler_similarity('xbcd', 'ybcd') == 0.8333333333333334
	assert strings.jaro_winkler_similarity('abxd', 'abyd') == 0.8666666666666667
}

fn test_levenshtein_distance_with_unequal_operand_lengths() {
	short := 'abcdefgh'
	long := short.repeat(64)
	assert strings.levenshtein_distance(long, short) == long.len - short.len
	assert strings.levenshtein_distance(short, long) == long.len - short.len
}

fn test_dice_coefficient_counts_utf8_byte_pairs() {
	expected := f32(4) / 7
	assert strings.dice_coefficient('éaéa', 'aé') == expected
	assert strings.dice_coefficient('aé', 'éaéa') == expected
}

// The similarity scores return f32, so the expected literals carry only the
// precision an f32 can represent.
fn test_levenshtein_distance_percentage_identical_strings_score_one() {
	assert strings.levenshtein_distance_percentage('one', 'one') == 100.0
	assert strings.levenshtein_distance_percentage('kitten', 'kitten') == 100.0
	assert strings.levenshtein_distance_percentage('a', 'a') == 100.0
}

fn test_levenshtein_distance_percentage_both_empty_is_identical() {
	both_empty := strings.levenshtein_distance_percentage('', '')
	assert both_empty == 100.0
}

fn test_levenshtein_distance_percentage_disjoint_strings_score_zero() {
	assert strings.levenshtein_distance_percentage('', 'two') == 0.0
	assert strings.levenshtein_distance_percentage('two', '') == 0.0
	assert strings.levenshtein_distance_percentage('ab', 'cd') == 0.0
}

fn test_levenshtein_distance_percentage_known_pairs() {
	assert strings.levenshtein_distance_percentage('cats', 'hats') == 75.0
	assert strings.levenshtein_distance_percentage('hugs', 'shrugs') == 66.666664
	assert strings.levenshtein_distance_percentage('broom', 'shroom') == 66.666664
	assert strings.levenshtein_distance_percentage('flomax', 'volmax') == 50.0
	assert strings.levenshtein_distance_percentage('kitten', 'sitting') == 57.142853
	assert strings.levenshtein_distance_percentage('one', 'two') == 0.0
}

fn test_levenshtein_distance_percentage_is_symmetric() {
	pairs := [['', 'two'], ['one', 'two'], ['cats', 'hats'], ['hugs', 'shrugs'], ['flomax', 'volmax'],
		['kitten', 'sitting'], ['abcd', 'dcba'], ['bananna', 'banana']]!
	for pair in pairs {
		forward := strings.levenshtein_distance_percentage(pair[0], pair[1])
		backward := strings.levenshtein_distance_percentage(pair[1], pair[0])
		assert forward == backward, 'pair ${pair} gave ${forward} and ${backward}'
	}
}

fn test_levenshtein_distance_percentage_matches_the_distance_divisor() {
	pairs := [['one', 'two'], ['cats', 'hats'], ['broom', 'shroom'], ['flomax', 'volmax'],
		['kitten', 'sitting'], ['bus', 'bat'], ['alphabet', 'alphabeta']]!
	for pair in pairs {
		distance := f64(strings.levenshtein_distance(pair[0], pair[1]))
		divisor := f64(longer_len(pair[0].len, pair[1].len))
		expected := (1.0 - distance / divisor) * 100.0
		got := f64(strings.levenshtein_distance_percentage(pair[0], pair[1]))
		assert abs_delta(got - expected) < 1e-4, 'pair ${pair}: got ${got}, want ${expected}'
	}
}

fn test_levenshtein_distance_percentage_stays_within_bounds() {
	words := ['', 'a', 'ab', 'kit', 'kitten', 'flomax', 'bananna', 'sitting']!
	for left in words {
		for right in words {
			score := strings.levenshtein_distance_percentage(left, right)
			assert score >= 0.0 && score <= 100.0, '(${left}, ${right}) gave ${score}'
		}
	}
}

fn test_dice_coefficient_identical_strings_score_one() {
	assert strings.dice_coefficient('one', 'one') == 1.0
	assert strings.dice_coefficient('a', 'a') == 1.0
	assert strings.dice_coefficient('abcd', 'abcd') == 1.0
}

fn test_dice_coefficient_with_an_empty_operand_is_zero() {
	assert strings.dice_coefficient('', '') == 0.0
	assert strings.dice_coefficient('', 'two') == 0.0
	assert strings.dice_coefficient('two', '') == 0.0
	assert strings.dice_coefficient('bananna', '') == 0.0
}

fn test_dice_coefficient_known_pairs() {
	assert strings.dice_coefficient('one', 'two') == 0.0
	assert strings.dice_coefficient('ab', 'cd') == 0.0
	assert strings.dice_coefficient('cats', 'hats') == 0.6666667
	assert strings.dice_coefficient('hugs', 'shrugs') == 0.5
	assert strings.dice_coefficient('broom', 'shroom') == 0.6666667
	assert strings.dice_coefficient('flomax', 'volmax') == 0.4
	assert strings.dice_coefficient('night', 'nacht') == 0.25
	assert strings.dice_coefficient('aaaa', 'aa') == 0.5
	assert strings.dice_coefficient('aaab', 'aaba') == 0.6666667
}

// A single-character pair can never produce a bigram, so the only way to a
// non-zero score is the `s1 == s2` shortcut.
fn test_dice_coefficient_single_character_pairs() {
	assert strings.dice_coefficient('a', 'a') == 1.0
	assert strings.dice_coefficient('a', 'b') == 0.0
	assert strings.dice_coefficient('x', 'y') == 0.0
}

fn test_dice_coefficient_is_symmetric() {
	pairs := [['', 'two'], ['one', 'two'], ['cats', 'hats'], ['hugs', 'shrugs'], ['flomax', 'volmax'],
		['night', 'nacht'], ['aaaa', 'aa'], ['bananna', 'banana']]
	for pair in pairs {
		forward := strings.dice_coefficient(pair[0], pair[1])
		backward := strings.dice_coefficient(pair[1], pair[0])
		assert forward == backward, 'pair ${pair} gave ${forward} and ${backward}'
	}
}

fn test_dice_coefficient_stays_within_bounds() {
	words := ['', 'a', 'ab', 'abc', 'abcd', 'aaaa', 'night', 'nacht']
	for left in words {
		for right in words {
			score := strings.dice_coefficient(left, right)
			assert score >= 0.0 && score <= 1.0, '(${left}, ${right}) gave ${score}'
		}
	}
}

fn longer_len(a int, b int) int {
	return if a >= b { a } else { b }
}

fn abs_delta(x f64) f64 {
	return if x < 0 { -x } else { x }
}

fn test_get_close_matches_ranking() {
	m := strings.get_close_matches('appel', ['apple', 'pear', 'ape', 'banana'], 60)
	assert m == ['apple', 'ape'], 'matches above cutoff, best first (ties keep order)'
	assert 'banana' !in m, 'unrelated candidates must be filtered by cutoff'
}

fn test_get_close_matches_exact() {
	m := strings.get_close_matches('kitten', ['sitting', 'kitten'], 60)
	assert m == ['kitten'], 'only the exact match clears a 60 cutoff here'
}

fn test_get_close_matches_cutoff_behaviour() {
	all := strings.get_close_matches('abc', ['a', 'ab', 'abcd'], 0)
	assert all == ['abcd', 'ab', 'a'], 'cutoff 0 returns everything, best first'
	zeroresults := strings.get_close_matches('abc', ['a', 'ab', 'abcd'], 99)
	assert zeroresults == [], 'no candidate reaches a 99 cutoff'
}

fn test_get_close_matches_empty() {
	assert strings.get_close_matches('a', []string{}, 60) == []
}

fn test_get_close_matches_equal_scores_keep_order() {
	candidates := ['abd', 'abe', 'abf', 'abg', 'abh', 'abi', 'abj', 'abk', 'abl', 'abm', 'abn',
		'abo', 'abp', 'abq', 'abr', 'abs', 'abt', 'abu', 'abv', 'abw']
	assert strings.get_close_matches('abc', candidates, 60) == candidates
	assert strings.get_close_matches('', ['', 'a'], 100) == ['']
}

// Insertions and deletions together cost at most limit, and their difference
// is fixed by the lengths. This bounds how far a path can leave the diagonal
// in each direction and still reach the final cell.
fn lev_reference(a string, b string, limit int) int {
	if a.len == 0 { return b.len }
	if b.len == 0 { return a.len }
	if a == b { return 0 }
	max_insertions := (limit + b.len - a.len) / 2
	max_deletions := (limit + a.len - b.len) / 2
	mut row := []int{len: a.len + 1, init: index}
	for index, byte_value in b {
		j := index + 1
		start := if j > max_insertions { j - max_insertions } else { 1 }
		end := if j + max_deletions < a.len { j + max_deletions } else { a.len }
		mut diag := if start == 1 { j - 1 } else { row[start - 1] }
		// Exclude stale cells just outside the band on either side.
		mut left := if start == 1 { j } else { limit + 1 }
		if end < a.len { row[end + 1] = limit + 1 }
		for i in start .. end + 1 {
			above := row[i]
			mut distance := diag
			if a[i - 1] != byte_value {
				if left < distance { distance = left }
				if above < distance { distance = above }
				distance++
			}
			row[i] = distance
			left = distance
			diag = above
		}
	}
	return row[a.len]
}

fn lev_check(a string, b string) {
	lev_check_bounded(a, b, longer_len(a.len, b.len))
}

fn lev_check_bounded(a string, b string, limit int) {
	if a.len - b.len > limit || b.len - a.len > limit {
		panic('edit bound below length difference')
	}
	expected := lev_reference(a, b, limit)
	if expected > limit { panic('reference distance exceeds edit bound ${limit}') }
	assert strings.levenshtein_distance(a, b) == expected
	assert strings.levenshtein_distance(b, a) == expected
}

fn test_levenshtein_adaptive_exhaustive() {
	// All binary strings of lengths zero through five.
	mut inputs := []string{cap: (1 << 6) - 1}
	inputs << ''
	for n in 1 .. 6 {
		mut bytes := []u8{len: n}
		for value in 0 .. (1 << n) {
			for i in 0 .. n { bytes[i] = u8((value >> i) & 1) }
			inputs << bytes.bytestr()
		}
	}
	for a in inputs {
		for b in inputs { lev_check(a, b) }
	}
}

struct LevRng {
mut:
	state u64
}

@[ignore_overflow]
fn lev_bytes(n int, alphabet int, mut rng LevRng) string {
	if n == 0 { return '' }
	mut bytes := []u8{len: n}
	for i in 0 .. n {
		rng.state ^= rng.state << 13
		rng.state ^= rng.state >> 7
		rng.state ^= rng.state << 17
		bytes[i] = u8(rng.state % u64(alphabet))
	}
	return bytes.bytestr()
}

const lev_left_lengths = [0, 1, 7, 8, 9, 31, 32, 63, 64, 65, 66, 95, 96, 97, 127, 128, 129, 191,
	192, 193, 255, 256, 257, 511, 512, 513]!
const lev_right_lengths = [0, 1, 8, 9, 63, 64, 65, 127, 128, 129, 257, 513]!
const lev_alphabet_sizes = [2, 26, 256]!

fn test_levenshtein_adaptive_boundaries() {
	mut rng := LevRng{ state: 0x345678abcd }
	for m in lev_left_lengths {
		for n in lev_right_lengths {
			for alphabet in lev_alphabet_sizes {
				lev_check(lev_bytes(m, alphabet, mut rng), lev_bytes(n, alphabet, mut rng))
			}
		}
	}
}

const lev_wavefront_lengths = [96, 128, 129, 256, 1024]!

fn test_levenshtein_adaptive_wavefront_and_bytes() {
	mut rng := LevRng{ state: 0x3485abcd }
	for n in lev_wavefront_lengths {
		a := lev_bytes(n, 256, mut rng)
		// Each case adds one more substitution. Keep the extra byte for the insertion case.
		mut b := a.bytes()
		b << u8(123)
		for edits in 0 .. 13 {
			if edits > 0 {
				b[(edits - 1) * (n - 1) / 12] ^= u8(1)
			}
			lev_check_bounded(a, b[..n].bytestr(), edits)
			lev_check_bounded(a, b[1..n].bytestr(), edits + 1)
			lev_check_bounded(a, b.bytestr(), edits + 1)
		}
	}
	lev_check('cafe\u0301', 'cafe')
	lev_check('\x00\xff\x80\x01', '\x00\x80\xff\x01')
}

const lev_edit_lengths = [128, 256, 1024, 4096]!
const lev_edit_counts = [9, 16, 32, 64, 96, 128]!

fn test_levenshtein_intermediate_edits() {
	mut rng := LevRng{ state: 0x45981f4d }
	for n in lev_edit_lengths {
		a := lev_bytes(n, 256, mut rng)
		for edits in lev_edit_counts {
			if edits > n { continue }
			mut b := a.bytes()
			for i in 0 .. edits {
				b[i * (n - 1) / (edits - 1)] ^= u8(1)
			}
			lev_check_bounded(a, b.bytestr(), edits)
			lev_check_bounded(a, b[1..].bytestr(), edits + 1)
		}
	}
}

const lev_affix_lengths = [0, 1, 7, 8, 15, 16, 17, 31, 32, 33, 63, 64, 65, 127, 128, 129]!

fn test_levenshtein_wide_affix_boundaries() {
	mut rng := LevRng{ state: 0xf1e72 }
	for n in lev_affix_lengths {
		prefix := lev_bytes(n, 256, mut rng)
		suffix := lev_bytes(n + 1, 256, mut rng)
		with_a := prefix + 'a' + suffix
		with_ab := prefix + 'ab' + suffix
		lev_check_bounded(with_a, prefix + 'b' + suffix, 1)
		lev_check_bounded(with_ab, prefix + 'x' + suffix, 2)
		lev_check_bounded(with_a, with_ab, 1)
	}
}

const lev_mask_alphabet_sizes = [31, 32]!

fn test_levenshtein_mask_table_boundary() {
	mut a := []u8{len: 1025}
	mut b := []u8{len: 1031}
	for alphabet in lev_mask_alphabet_sizes {
		for i in 0 .. a.len {
			a[i] = u8(i % alphabet)
		}
		for i in 0 .. b.len {
			b[i] = u8((i * 7 + 1) % alphabet)
		}
		lev_check(a.bytestr(), b.bytestr())
	}
}

fn check_pairs(words []string) {
	before := words.clone()
	got := strings.levenshtein_pairs(words) or { panic(err) }
	mut expected := []int{cap: words.len * (words.len - 1) / 2}
	for i, a in words {
		for j in i + 1 .. words.len {
			expected << strings.levenshtein_distance(a, words[j])
		}
	}
	assert got == expected
	assert words == before
}

fn test_levenshtein_pairs_order_and_bytes() {
	check_pairs([])
	check_pairs(['a'])
	check_pairs(['kitten', '', 'sitting', 'kitten', 'a\x00b', 'a\x00c', 'é', 'e', '🙂',
		'x'.repeat(67)])
	all := []u8{len: 256, init: u8(index)}.bytestr()
	check_pairs([all, all.reverse(), all[1..], '', all[..64], all[64..], all.repeat(5)])
}

const lev_pair_lengths = [65, 1, 63, 127, 128, 129, 64, 7, 8, 9, 17, 18, 255, 256, 257, 1023, 1024,
	1025, 1026, 130, 66, 67, 75, 90, 99, 100, 103, 111, 2, 3, 4, 5, 6]!

fn test_levenshtein_pairs_batches_and_carries() {
	mut words := []string{cap: lev_pair_lengths.len}
	for n in lev_pair_lengths {
		words << []u8{len: n, init: u8((index * 17 + n) % 7)}.bytestr()
	}
	check_pairs(words)
	check_pairs(words.reverse())
}

fn test_levenshtein_pairs_count_overflow() {
	limit := if max_int == max_i32 { 32768 } else { 65536 }
	words := []string{len: limit + 1}
	if _ := strings.levenshtein_pairs(words) {
		assert false
	}
}

fn test_levenshtein_pairs_partial_batches() {
	// 67 generated words followed by seven extra entries.
	mut words := []string{cap: 67 + 7}
	for n in 2 .. 69 {
		words << []u8{len: n, init: u8((index + n) % 3)}.bytestr()
	}
	words << ['a'.repeat(130), 'a'.repeat(4), 'b'.repeat(8), '', '', words[32], words[65]]
	check_pairs(words)
}

fn test_split_after() {
	assert split_after('a.b.c', '.') == ['a.', 'b.', 'c']
	assert split_after('a.b.', '.') == ['a.', 'b.', ''], 'trailing separator yields a final empty piece, like Go'
	assert split_after('abc', '.') == ['abc']
	assert split_after('', '.') == ['']
	assert split_after('a::b::c', '::') == ['a::', 'b::', 'c']
	assert split_after('a-b', 'xyz') == ['a-b']
	assert split_after('abc', '') == ['abc']
	assert split_after('...', '.') == ['.', '.', '.', '']
}

fn test_equal_fold() {
	assert equal_fold('Go', 'GO')
	assert equal_fold('go', 'GO')
	assert equal_fold('', '')
	assert equal_fold('Abc123!', 'aBC123!')
	assert !equal_fold('Go', 'Go!')
	assert !equal_fold('abc', 'abd')
	assert !equal_fold('Ä', 'ä'), 'non-ASCII is not folded'
	assert equal_fold('Ä', 'Ä')
	// the word fast path folds 8 bytes at a time; check the word boundaries
	assert equal_fold('aBcDeFgHiJkLmNoP', 'AbCdEfGhIjKlMnOp')
	assert equal_fold('aBcDeFgHiJkLmNoPq', 'AbCdEfGhIjKlMnOpQ')
	assert equal_fold('ABCDEFGHIJKLMNOPQRSTUVWXYZabcdef', 'abcdefghijklmnopqrstuvwxyzABCDEF')
	assert equal_fold('AAAAAAAAAAAAAAAAA', 'aaaaaaaaaaaaaaaaa')
	assert equal_fold('ABCDEFGHIJKLMNOPq', 'abcdefghijklmnopQ')
	assert !equal_fold('ABCDEFGHIJKLMNOPq', 'abcdefghijklmnopX')
	assert !equal_fold('A'.repeat(17), 'a'.repeat(16) + 'b')
	assert equal_fold('A'.repeat(64) + 'x', 'a'.repeat(64) + 'X')
	assert !equal_fold('A'.repeat(64) + 'x', 'a'.repeat(64) + 'y')
	assert !equal_fold('A'.repeat(32) + 'x', 'a'.repeat(32) + 'y')
	assert !equal_fold('A'.repeat(15) + 'Ä', 'a'.repeat(15) + 'ä'), 'non-ASCII is not folded'
	assert equal_fold('A'.repeat(15) + 'Ä', 'a'.repeat(15) + 'Ä')
}

fn test_equal_fold_every_byte_pair_in_a_word() {
	// Only 'A'..'Z' fold to 'a'..'z'. All other positions differ only in case.
	for pos in [0, 4, 7, 8]! {
		left := byte_variants_at(`Q`, pos)
		right := byte_variants_at(`q`, pos)
		for x, a in left {
			fx := if x >= `A` && x <= `Z` { x + 32 } else { x }
			for y, b in right {
				fy := if y >= `A` && y <= `Z` { y + 32 } else { y }
				assert equal_fold(a, b) == (fx == fy), '${x} ${y} ${pos}'
			}
		}
	}
}

fn test_last_index_any() {
	assert last_index_any('abcabc', 'bc') == 5
	assert last_index_any('hello', 'lo') == 4
	assert last_index_any('hello', 'z') == -1
	assert last_index_any('', 'a') == -1
	assert last_index_any('abc', '') == -1
	assert last_index_any('aaa', 'a') == 2
	assert last_index_any('a.b.c', '.') == 3
}

const last_index_byte_counts = [1, 2, 4, 5, 8, 16, 31, 64, 256]!

fn test_last_index_any_all_byte_values() {
	mut bytes := []u8{len: 256}
	for i in 0 .. bytes.len {
		bytes[i] = u8(i)
	}
	source := bytes.bytestr()
	for count in last_index_byte_counts {
		assert last_index_any(source, bytes[..count].bytestr()) == count - 1
		assert last_index_any(source, bytes[256 - count..].bytestr()) == 255
	}
	assert last_index_any(bytes[..64].bytestr(), bytes[64..128].bytestr()) == -1
	assert last_index_any('abcabc', 'zzzzy') == -1
	assert last_index_any('abcabc', 'zzzcb') == 5
}

fn test_last_index_any_short_input_fallback() {
	// s.len < chars.len / 4: both hits and misses must use the direct scan.
	assert last_index_any('za', 'abcdefghijklmnop') == 1
	assert last_index_any('az', 'abcdefghijklmnop') == 0
	assert last_index_any('yz', 'abcdefghijklmnop') == -1
}

fn test_last_index_any_last_byte_fast_path() {
	assert last_index_any('xxxxxxxxz', 'yz') == 8
	assert last_index_any('xxxxxxxxz', 'abcdeyz') == 8
	assert last_index_any('xxxxxxxxz', 'abcde') == -1
}

fn test_contains_rune() {
	assert contains_rune('héllo', `é`)
	assert !contains_rune('hello', `é`)
	assert contains_rune('abc', `b`)
	assert !contains_rune('', `a`)
	assert contains_rune('日本語', `本`)
}

fn test_text_ops_boundaries_and_unicode_contracts() {
	assert split_after('é::文::', '::') == ['é::', '文::', '']
	assert split_after('', '') == ['']
	assert split_after('aba', 'aba') == ['aba', '']
	assert last_index_any('aéz', 'é') == 2
	assert last_index_any('é', 'ø') == 0, 'this API intentionally searches bytes'
	assert contains_rune('x😀y', `😀`)
	assert !contains_rune('é', `ø`)
	assert equal_fold('Vé', 'vé')
	assert !equal_fold('VÉ', 'vé')
}

fn test_fields_func() {
	f := fn (r rune) bool {
		return r == `,`
	}
	assert fields_func('a,b,,c', f) == ['a', 'b', 'c']
	assert fields_func(',,', f) == []string{}
	assert fields_func('', f) == []string{}
}

fn test_fields_func_decodes_runes() {
	f := fn (r rune) bool {
		return r == `é`
	}
	assert fields_func('uév', f) == ['u', 'v']
	f_c3 := fn (r rune) bool {
		return r == rune(0xc3)
	}
	assert fields_func('é', f_c3) == ['é']
}

fn test_count_rune() {
	assert count_rune('hello', `l`) == 2
	assert count_rune('日本日', `日`) == 2
	assert count_rune('', `a`) == 0
}

fn test_index_rune() {
	assert index_rune('hello', `e`) == 1
	assert index_rune('hello', `z`) == -1
	assert index_rune('héllo', `é`) == 1
}

fn test_last_index_rune() {
	assert last_index_rune('hello', `l`) == 3
	assert last_index_rune('hello', `z`) == -1
	assert last_index_rune('héllo', `l`) == 4
	assert last_index_rune('', `a`) == -1
	assert last_index_rune('éaé', `é`) == 3
	assert last_index_rune('café', `é`) == 3
}

fn test_index_rune_tracks_consumed_bytes() {
	ss := [u8(0xff), 0x61].bytestr()
	assert index_rune(ss, `a`) == 1
	assert last_index_rune(ss, `a`) == 1
}

fn test_to_valid_utf8() {
	assert to_valid_utf8('abc', '') == 'abc'
	assert to_valid_utf8('café', '?') == 'café'
	assert to_valid_utf8('', '?') == ''
}

fn test_to_valid_utf8_preserves_valid_sequences() {
	s := [u8(0x63), 0x61, 0x66, 0xc3, 0xa9, 0xff, 0xe9, 0x9b, 0xaa].bytestr()
	want := [u8(0x63), 0x61, 0x66, 0xc3, 0xa9, u8(`?`), 0xe9, 0x9b, 0xaa].bytestr()
	assert to_valid_utf8(s, '?') == want
}

fn test_to_valid_utf8_replaces_each_invalid_run_once() {
	// Like Go's strings.ToValidUTF8, a run of invalid bytes gets one replacement.
	assert to_valid_utf8([u8(0xff), 0xfe, 0x61].bytestr(), '?') == '?a'
	assert to_valid_utf8([u8(0xe9), 0x9b].bytestr(), '?') == '?', 'truncated sequence'
	assert to_valid_utf8([u8(0xed), 0xa0, 0x80].bytestr(), '?') == '?', 'surrogate'
	assert to_valid_utf8([u8(0x61), 0xff, 0x62, 0xfe, 0xfd].bytestr(), '\uFFFD') == 'a\uFFFDb\uFFFD'
	assert to_valid_utf8([u8(0xff), 0xc3, 0xa9, 0xff].bytestr(), '') == 'é'
}

fn test_cut() {
	before, after, found := cut('a=b', '=')
	assert found
	assert before == 'a'
	assert after == 'b'
	b2, a2, f2 := cut('a=b=c', '=')
	assert f2
	assert b2 == 'a'
	assert a2 == 'b=c'
	b3, a3, f3 := cut('nope', '=')
	assert !f3
	assert b3 == 'nope'
	assert a3 == ''
}

fn test_cut_prefix() {
	s, ok := cut_prefix('abc', 'ab')
	assert ok
	assert s == 'c'
	s2, ok2 := cut_prefix('abc', 'x')
	assert !ok2
	assert s2 == 'abc'
}

fn test_cut_suffix() {
	s, ok := cut_suffix('abc', 'bc')
	assert ok
	assert s == 'a'
	s2, ok2 := cut_suffix('abc', 'x')
	assert !ok2
	assert s2 == 'abc'
}

fn test_cut_unicode() {
	// V strings are UTF-8 and indexing/slicing are byte-based, matching Go.
	before, after, found := cut('café=rest', '=')
	assert found
	assert before == 'café'
	assert after == 'rest'
	// multibyte separator
	b, a, f := cut('hello—world', '—')
	assert f
	assert b == 'hello'
	assert a == 'world'
	// absent separator with multibyte content
	b2, a2, f2 := cut('café', '=')
	assert !f2
	assert b2 == 'café'
	assert a2 == ''
	// unicode separator
	bu, au, fu := cut('αβγ—δε', '—')
	assert fu
	assert bu == 'αβγ'
	assert au == 'δε'
	// unicode separator absent
	bu2, au2, fu2 := cut('αβγδε', '—')
	assert !fu2
	assert bu2 == 'αβγδε'
	assert au2 == ''
	// empty separator
	be, ae, fe := cut('café', '')
	assert fe
	assert be == ''
	assert ae == 'café'
}

fn test_cut_prefix_unicode() {
	s, ok := cut_prefix('cafésuffix', 'café')
	assert ok
	assert s == 'suffix'
	s2, ok2 := cut_prefix('cafésuffix', 'cafe')
	assert !ok2
	assert s2 == 'cafésuffix'
}

fn test_cut_suffix_unicode() {
	s, ok := cut_suffix('prefixcafé', 'café')
	assert ok
	assert s == 'prefix'
	s2, ok2 := cut_suffix('prefixcafé', 'cafe')
	assert !ok2
	assert s2 == 'prefixcafé'
}

fn test_cut_empty_inputs_and_boundaries() {
	b0, a0, f0 := cut('', '')
	assert f0
	assert b0 == ''
	assert a0 == ''
	b1, a1, f1 := cut('', '=')
	assert !f1
	assert b1 == ''
	assert a1 == ''
	b2, a2, f2 := cut('abc', 'abc')
	assert f2
	assert b2 == ''
	assert a2 == ''
	b3, a3, f3 := cut('=abc=', '=')
	assert f3
	assert b3 == ''
	assert a3 == 'abc='
	b4, a4, f4 := cut('abc=', '=')
	assert f4
	assert b4 == 'abc'
	assert a4 == ''
	b5, a5, f5 := cut('abc', 'abcd')
	assert !f5
	assert b5 == 'abc'
	assert a5 == ''
}

const empty_affix_inputs = ['', 'abc']!

fn test_cut_empty_affixes() {
	for s in empty_affix_inputs {
		without_prefix, has_prefix := cut_prefix(s, '')
		assert has_prefix
		assert without_prefix == s
		without_suffix, has_suffix := cut_suffix(s, '')
		assert has_suffix
		assert without_suffix == s
	}
}

const whole_affix_inputs = ['abc', 'café']!

fn test_cut_affixes_match_whole_strings_and_remove_once() {
	for s in whole_affix_inputs {
		without_prefix, has_prefix := cut_prefix(s, s)
		assert has_prefix
		assert without_prefix == ''
		without_suffix, has_suffix := cut_suffix(s, s)
		assert has_suffix
		assert without_suffix == ''
		doubled := s + s
		prefix_once, prefix_found := cut_prefix(doubled, s)
		assert prefix_found
		assert prefix_once == s
		suffix_once, suffix_found := cut_suffix(doubled, s)
		assert suffix_found
		assert suffix_once == s
		long_prefix, no_prefix := cut_prefix(s, doubled)
		assert !no_prefix
		assert long_prefix == s
		long_suffix, no_suffix := cut_suffix(s, doubled)
		assert !no_suffix
		assert long_suffix == s
	}
}

fn test_cut_preserves_binary_content() {
	s := [u8(0xff), 0, 0xfe].bytestr()
	before, after, found := cut(s, '\x00')
	assert found
	assert before.bytes() == [u8(0xff)]
	assert after.bytes() == [u8(0xfe)]
	without_prefix, has_prefix := cut_prefix(s, [u8(0xff), 0].bytestr())
	assert has_prefix
	assert without_prefix.bytes() == [u8(0xfe)]
	without_suffix, has_suffix := cut_suffix(s, [u8(0), 0xfe].bytestr())
	assert has_suffix
	assert without_suffix.bytes() == [u8(0xff)]
}

fn test_cut_last() {
	b, a, f := cut_last('a=b', '=')
	assert f && b == 'a' && a == 'b'
	b2, a2, f2 := cut_last('a=b=c', '=')
	assert f2 && b2 == 'a=b' && a2 == 'c'
	b3, a3, f3 := cut_last('nope', '=')
	assert !f3 && b3 == 'nope' && a3 == ''
	// An empty separator matches at the end, unlike cut:
	b4, a4, f4 := cut_last('abc', '')
	assert f4 && b4 == 'abc' && a4 == ''
	b5, a5, f5 := cut_last('', '')
	assert f5 && b5 == '' && a5 == ''
	b6, a6, f6 := cut_last('', '=')
	assert !f6 && b6 == '' && a6 == ''
	// Separator at the start or the end:
	b7, a7, f7 := cut_last('=abc', '=')
	assert f7 && b7 == '' && a7 == 'abc'
	b8, a8, f8 := cut_last('abc=', '=')
	assert f8 && b8 == 'abc' && a8 == ''
	// Only the last occurrence is cut:
	b9, a9, f9 := cut_last('x.y.z', '.')
	assert f9 && b9 == 'x.y' && a9 == 'z'
}

fn test_cut_last_unicode() {
	b, a, f := cut_last('café=rest', '=')
	assert f && b == 'café' && a == 'rest'
	b2, a2, f2 := cut_last('hello—world', '—')
	assert f2 && b2 == 'hello' && a2 == 'world'
	b3, a3, f3 := cut_last('αβγ—δε', '—')
	assert f3 && b3 == 'αβγ' && a3 == 'δε'
	b4, a4, f4 := cut_last('αβγδε', '—')
	assert !f4 && b4 == 'αβγδε' && a4 == ''
}

fn test_cut_last_preserves_binary_content() {
	s := [u8(0xff), 0, 0xfe].bytestr()
	before, after, found := cut_last(s, '\x00')
	assert found
	assert before.bytes() == [u8(0xff)]
	assert after.bytes() == [u8(0xfe)]
}

fn test_pad_left() {
	assert pad_left('abc', 6, ' ') == '   abc'
	assert pad_left('abc', 6, '-') == '---abc'
	assert pad_left('abc', 3, '-') == 'abc'
	assert pad_left('abc', 6, 'xy') == 'xyxabc'
	assert pad_left('', 3, '-') == '---'
	assert pad_left('abc', 6, '') == 'abc'
}

fn test_pad_right() {
	assert pad_right('abc', 6, ' ') == 'abc   '
	assert pad_right('abc', 6, '-') == 'abc---'
	assert pad_right('abc', 6, 'xy') == 'abcxyx'
}

fn test_center() {
	assert center('abc', 7, ' ') == '  abc  '
	assert center('abc', 8, ' ') == '  abc   '
	assert center('abc', 6, '-') == '-abc--'
	assert center('abc', 3, '-') == 'abc'
}

fn test_zfill() {
	assert zfill('42', 5) == '00042'
	assert zfill('-42', 5) == '-0042'
	assert zfill('+42', 5) == '+0042'
	assert zfill('42', 2) == '42'
	assert zfill('', 3) == '000'
}

fn test_pad_unicode() {
	assert pad_left('😀', 3, '-') == '--😀'
	assert zfill('😀', 4) == '000😀'
}

const short_padding_widths = [-10, 0, 1, 2]!

fn test_padding_nonpositive_and_short_widths() {
	for width in short_padding_widths {
		assert pad_left('é😀', width, '界') == 'é😀'
		assert pad_right('é😀', width, '界') == 'é😀'
		assert center('é😀', width, '界') == 'é😀'
		assert zfill('é😀', width) == 'é😀'
	}
	assert pad_right('abc', 8, '') == 'abc'
	assert center('abc', 8, '') == 'abc'
	assert pad_left('', 0, '-') == ''
	assert pad_right('', -1, '-') == ''
	assert center('', 0, '-') == ''
	assert zfill('', -1) == ''
}

fn test_padding_repeats_complete_unicode_runes() {
	assert pad_left('é', 4, '界😀') == '界😀界é'
	assert pad_right('é', 4, '界😀') == 'é界😀界'
	assert center('é', 6, '界😀') == '界😀é界😀界'
	assert pad_right('', 3, '界😀') == '界😀界'
	assert center('', 3, '界😀') == '界界😀'
}

fn test_center_extra_padding_is_always_on_the_right() {
	assert center('ab', 5, '-') == '-ab--'
	assert center('abc', 6, '-') == '-abc--'
	assert center('ab', 3, 'xy') == 'abx'
}

fn test_zfill_sign_and_unicode() {
	assert zfill('+', 3) == '+00'
	assert zfill('-', 3) == '-00'
	assert zfill('-é😀', 5) == '-00é😀'
	assert zfill('+é😀', 5) == '+00é😀'
	assert zfill('−42', 5) == '00−42'
	assert zfill(' -42', 6) == '00 -42'
	assert zfill('--42', 6) == '-00-42'
}

const zfill_signs = [u8(`+`), u8(`-`)]!

fn test_zfill_preserves_body_bytes_after_sign() {
	for sign in zfill_signs {
		input := [sign, u8(0xff), u8(0)].bytestr()
		expected := [sign, u8(`0`), u8(`0`), u8(0xff), u8(0)].bytestr()
		assert zfill(input, 5) == expected
	}
}

fn test_indent() {
	assert indent('a\nb', '> ', false) == '> a\n> b'
	assert indent('a\nb', '> ', true) == 'a\n> b'
	assert indent('', '--', false) == '--'
	assert indent('x', '--', true) == 'x'
}

fn test_indent_code_block() {
	src := 'fn main() {\nprintln(1)\n}'
	assert indent(src, '\t', true) == 'fn main() {\n\tprintln(1)\n\t}'
}
