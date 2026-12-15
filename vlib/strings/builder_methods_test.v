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
