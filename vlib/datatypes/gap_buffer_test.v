module datatypes

fn test_gap_buffer_empty_state_and_errors() ! {
	mut gb := new_gap_buffer('')
	assert gb.len() == 0
	assert gb.is_empty()
	assert gb.cursor() == 0
	assert gb.to_string() == ''
	gb.insert('')
	assert gb.is_empty()
	gb.move_cursor(0)!
	gb.delete(0)!
	gb.backspace(0)!

	if _ := gb.move_cursor(-1) {
		return error('expected negative cursor position to fail')
	} else {
		assert err.msg() == 'datatypes: GapBuffer cursor position -1 is out of bounds for length 0'
	}
	if _ := gb.move_cursor(1) {
		return error('expected out-of-range cursor position to fail')
	} else {
		assert err.msg() == 'datatypes: GapBuffer cursor position 1 is out of bounds for length 0'
	}
	if _ := gb.delete(-1) {
		return error('expected negative delete count to fail')
	} else {
		assert err.msg() == 'datatypes: GapBuffer delete range [0, -1) is out of bounds for length 0'
	}
	if _ := gb.delete(1) {
		return error('expected out-of-range delete count to fail')
	} else {
		assert err.msg() == 'datatypes: GapBuffer delete range [0, 1) is out of bounds for length 0'
	}
	if _ := gb.backspace(-1) {
		return error('expected negative backspace count to fail')
	} else {
		assert err.msg() == 'datatypes: GapBuffer backspace range [1, 0) is out of bounds for cursor position 0'
	}
	if _ := gb.backspace(1) {
		return error('expected out-of-range backspace count to fail')
	} else {
		assert err.msg() == 'datatypes: GapBuffer backspace range [-1, 0) is out of bounds for cursor position 0'
	}
	assert gb.cursor() == 0
	assert gb.to_string() == ''
}

fn test_gap_buffer_insert_and_cursor_moves() ! {
	mut gb := new_gap_buffer('world')
	assert gb.len() == 5
	assert !gb.is_empty()
	assert gb.cursor() == 5
	gb.insert('!')
	assert gb.to_string() == 'world!'
	assert gb.cursor() == 6

	gb.move_cursor(0)!
	assert gb.cursor() == 0
	gb.insert('hello ')
	assert gb.to_string() == 'hello world!'
	assert gb.cursor() == 6

	gb.move_cursor(6)!
	gb.insert('dear ')
	assert gb.to_string() == 'hello dear world!'
	assert gb.len() == 17

	gb.move_cursor(11)!
	assert gb.cursor() == 11
	gb.move_cursor(17)!
	assert gb.cursor() == 17
	gb.insert('?')
	assert gb.to_string() == 'hello dear world!?'
	assert gb.cursor() == 18
}

fn test_gap_buffer_delete_and_backspace() ! {
	mut gb := new_gap_buffer('hello world')
	gb.move_cursor(5)!
	gb.delete(0)!
	assert gb.to_string() == 'hello world'
	gb.delete(6)!
	assert gb.to_string() == 'hello'
	assert gb.cursor() == 5
	assert gb.len() == 5

	gb.move_cursor(0)!
	gb.backspace(0)!
	assert gb.to_string() == 'hello'
	if _ := gb.backspace(1) {
		return error('expected backspace at the start to fail')
	} else {
		assert err.msg() == 'datatypes: GapBuffer backspace range [-1, 0) is out of bounds for cursor position 0'
	}

	gb.move_cursor(5)!
	gb.backspace(5)!
	assert gb.is_empty()
	assert gb.cursor() == 0
	assert gb.to_string() == ''
	gb.insert('again')
	assert gb.to_string() == 'again'
	assert gb.cursor() == 5
}

fn test_gap_buffer_delete_and_backspace_bounds() ! {
	mut gb := new_gap_buffer('hello world')
	gb.move_cursor(5)!
	gb.backspace(2)!
	assert gb.to_string() == 'hel world'
	assert gb.cursor() == 3

	gb.delete(4)!
	assert gb.to_string() == 'helld'
	assert gb.cursor() == 3

	if _ := gb.delete(10) {
		return error('expected out-of-range delete count to fail')
	} else {
		assert err.msg() == 'datatypes: GapBuffer delete range [3, 13) is out of bounds for length 5'
	}
	if _ := gb.backspace(4) {
		return error('expected out-of-range backspace count to fail')
	} else {
		assert err.msg() == 'datatypes: GapBuffer backspace range [-1, 3) is out of bounds for cursor position 3'
	}
	assert gb.to_string() == 'helld'
	assert gb.cursor() == 3
	gb.insert('o')
	assert gb.to_string() == 'helold'
}

fn test_gap_buffer_unicode_bytes_roundtrip() ! {
	mut gb := new_gap_buffer('Привет')
	assert gb.len() == 12
	assert gb.to_string() == 'Привет'
	gb.insert(' мир')
	assert gb.to_string() == 'Привет мир'
	gb.move_cursor(0)!
	gb.delete(2)!
	assert gb.to_string() == 'ривет мир'
	gb.insert('П')
	assert gb.to_string() == 'Привет мир'
	gb.move_cursor(19)!
	gb.backspace(7)!
	assert gb.to_string() == 'Привет'
	assert gb.cursor() == 12
}

fn test_gap_buffer_growth_and_many_edits_match_reference() ! {
	mut gb := new_gap_buffer('seed')
	mut reference := 'seed'
	mut cursor := reference.len
	for step in 0 .. 400 {
		position := (step * 37 + 11) % (reference.len + 1)
		gb.move_cursor(position)!
		cursor = position
		if step % 3 == 0 {
			available := reference.len - cursor
			if available > 0 {
				count := (step % available) + 1
				gb.delete(count)!
				reference = reference[..cursor] + reference[cursor + count..]
			}
		} else if step % 3 == 1 && cursor > 0 {
			count := (step % cursor) + 1
			gb.backspace(count)!
			cursor -= count
			reference = reference[..cursor] + reference[cursor + count..]
		} else {
			text := 'ab${step % 10}'
			gb.insert(text)
			reference = reference[..cursor] + text + reference[cursor..]
			cursor += text.len
		}
		assert gb.cursor() == cursor
		assert gb.len() == reference.len
		assert gb.to_string() == reference
	}
	assert gb.to_string() == reference
}

fn test_gap_buffer_insert_large_text_into_middle() ! {
	mut gb := new_gap_buffer('A'.repeat(5000))
	gb.move_cursor(2500)!
	inserted := 'B'.repeat(7000)
	expected := 'A'.repeat(2500) + inserted.clone() + 'A'.repeat(2500)
	gb.insert(inserted)
	assert gb.len() == expected.len
	assert gb.cursor() == 9500
	assert gb.to_string() == expected
	gb.backspace(7000)!
	assert gb.to_string() == 'A'.repeat(5000)
	assert gb.cursor() == 2500
}

fn test_gap_buffer_capacity_bounds() ! {
	limit := max_int - 64
	half := max_int / 2 + 1
	assert gap_buffer_capacity(half, u64(half))! == limit
	assert gap_buffer_capacity(half, u64(half) + 1)! == limit
	assert gap_buffer_capacity(16, u64(limit))! == limit
	if _ := gap_buffer_capacity(16, u64(limit) + 1) {
		return error('expected excessive text length to fail')
	}
}

fn test_gap_buffer_extreme_ranges() ! {
	mut gb := new_gap_buffer('a')
	if _ := gb.delete(max_int) {
		return error('expected excessive delete count to fail')
	} else {
		assert err.msg() == 'datatypes: GapBuffer delete count ${max_int} is out of bounds at cursor 1'
	}
	if _ := gb.backspace(min_int) {
		return error('expected negative backspace count to fail')
	} else {
		assert err.msg() == 'datatypes: GapBuffer backspace count ${min_int} is out of bounds at cursor 1'
	}
	assert gb.to_string() == 'a'
	assert gb.cursor() == 1
}
