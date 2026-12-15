import strings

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
