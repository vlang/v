import strings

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
	assert b.str() == 'xyz!'
	assert b.byte_at(3) == `!`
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

fn test_builder_append_copy_boundaries() {
	for initial_cap in [0, 4096] {
		mut b := strings.new_builder(initial_cap)
		mut expected := []u8{}
		for size in [0, 1, 2, 3, 4, 7, 8, 15, 16, 31, 32, 63, 64, 65] {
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

fn test_builder_append_borrows_own_buffer() {
	for initial_cap in [6, 7, 32] {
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

fn test_empty_builder() {
	mut b := strings.new_builder(0)
	for n in [-1, 0, 1, 99] {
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

fn test_transfer_appends_and_reuses_source_capacity() {
	for capacity in [2, 128] {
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

fn test_transfer_empty_source_and_self_leave_storage_unchanged() {
	mut source := strings.new_builder(32)
	mut target := strings.new_builder(16)
	source_data := source.data
	target_data := target.data
	for text in ['', 'hello'] {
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

// Keep the intentional aliases even when these tests run with autofree.
@[manualfree]
fn test_transfer_alias_with_offset_detaches_before_growth() {
	for capacity in [6, 64] {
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

@[manualfree]
fn test_transfer_slice_aliases_preserve_other_views() {
	for source_is_slice in [false, true] {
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
	for use_slice in [false, true] {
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
