module ascii85

fn test_round_trip_empty() {
	assert encode([]u8{}) == ''
	assert decode('')!.len == 0
}

fn test_round_trip_short() {
	for n in 0 .. 20 {
		mut data := []u8{len: n}
		for i in 0 .. n {
			data[i] = u8((i * 37 + 11) % 256)
		}
		enc := encode(data)
		dec := decode(enc)!
		assert dec == data
	}
}

fn test_zero_group() {
	zeros := [8]u8{}
	// The encoder and comparison only read this eight-byte fixture.
	data := unsafe { (&zeros[0]).vbytes(zeros.len) }
	enc := encode(data)
	assert enc == 'zz'
	assert decode(enc)! == data
}

const ascii85_man_data = [u8(`M`), `a`, `n`]!
const ascii85_man_space_data = [u8(`M`), `a`, `n`, ` `]!
const ascii85_greeting_data = [u8(`H`), `e`, `l`, `l`, `o`, `,`, ` `, `W`, `o`, `r`, `l`, `d`,
	`!`]!

// The views keep the byte lengths of the known vectors and are only read.
const ascii85_man_bytes = unsafe { (&ascii85_man_data[0]).vbytes(ascii85_man_data.len) }
const ascii85_man_space_bytes = unsafe { (&ascii85_man_space_data[0]).vbytes(ascii85_man_space_data.len) }
const ascii85_greeting_bytes = unsafe { (&ascii85_greeting_data[0]).vbytes(ascii85_greeting_data.len) }

fn test_known() {
	assert encode(ascii85_man_bytes) == '9jqo'
	assert decode('9jqo')! == ascii85_man_bytes
	assert encode(ascii85_man_space_bytes) == '9jqo^'
	assert decode('9jqo^')! == ascii85_man_space_bytes
	assert encode(ascii85_greeting_bytes) == '87cURD_*#4DfTZ)+T'
	assert decode('87cURD_*#4DfTZ)+T')! == ascii85_greeting_bytes
}

fn test_whitespace_ignored() {
	assert decode('9jqo\n')! == ascii85_man_bytes
}

fn test_invalid_char() {
	if _ := decode('~') {
		assert false
	} else {
		assert err.msg().contains('invalid character')
	}
}

fn test_maximum_value_and_partial_groups() {
	one := [1]u8{init: 0xff}
	two := [2]u8{init: 0xff}
	three := [3]u8{init: 0xff}
	four := [4]u8{init: 0xff}
	// Each borrowed view has the same size as its backing array.
	one_byte := unsafe { (&one[0]).vbytes(one.len) }
	two_bytes := unsafe { (&two[0]).vbytes(two.len) }
	three_bytes := unsafe { (&three[0]).vbytes(three.len) }
	four_bytes := unsafe { (&four[0]).vbytes(four.len) }
	assert encode(one_byte) == 'rr'
	assert encode(two_bytes) == 's8N'
	assert encode(three_bytes) == 's8W*'
	assert encode(four_bytes) == 's8W-!'
	assert decode('rr')! == one_byte
	assert decode('s8N')! == two_bytes
	assert decode('s8W*')! == three_bytes
	assert decode('s8W-!')! == four_bytes
}

const full_group_overflows = ['s8W-"', 'uuuuu', 'z s8W-"']!

fn test_decode_rejects_full_group_overflow() {
	for text in full_group_overflows {
		if _ := decode(text) {
			assert false, text
		} else {
			assert err.msg().contains('overflow')
		}
	}
}

const partial_group_overflows = ['uu', 'uuu', 'uuuu', 's8W-', 's8W-!uu']!

fn test_decode_rejects_partial_group_overflow() {
	for text in partial_group_overflows {
		if _ := decode(text) {
			assert false, text
		} else {
			assert err.msg().contains('overflow')
		}
	}
}

fn test_zero_remainders_do_not_use_shortcut() {
	one := [1]u8{}
	two := [2]u8{}
	three := [3]u8{}
	five := [5]u8{}
	// The backing arrays end at the original boundary of each input.
	one_byte := unsafe { (&one[0]).vbytes(one.len) }
	two_bytes := unsafe { (&two[0]).vbytes(two.len) }
	three_bytes := unsafe { (&three[0]).vbytes(three.len) }
	five_bytes := unsafe { (&five[0]).vbytes(five.len) }
	assert encode(one_byte) == '!!'
	assert encode(two_bytes) == '!!!'
	assert encode(three_bytes) == '!!!!'
	assert encode(five_bytes) == 'z!!'
	assert decode('!!')! == one_byte
	assert decode('!!!')! == two_bytes
	assert decode('!!!!')! == three_bytes
	assert decode('z!!')! == five_bytes
}

fn test_whitespace_inside_groups_and_around_shortcuts() {
	expected := [u8(`M`), `a`, `n`, ` `, 0, 0, 0, 0]!
	// The comparison only reads the eight expected bytes.
	wire := unsafe { (&expected[0]).vbytes(expected.len) }
	assert decode(' \t\n\r\f\v9 j\tq\no\r^\fz\v')! == wire
	assert decode('9 j\tq\no\r')! == ascii85_man_bytes
	assert decode(' \t\n\r\f\v')!.len == 0
}

const misplaced_shortcuts = ['!z', '!!z', '!!!z', '!!!!z', '! \tz']!
const invalid_tails = ['!', 'z!', '!!!!! !']!
const invalid_characters = ['v', 'y', '\x80', '<~z~>']!

fn test_decode_rejects_misplaced_shortcuts_and_short_tails() {
	for text in misplaced_shortcuts {
		if _ := decode(text) {
			assert false, text
		} else {
			assert err.msg().contains('z inside group')
		}
	}
	for text in invalid_tails {
		if _ := decode(text) {
			assert false, text
		} else {
			assert err.msg().contains('invalid trailing group')
		}
	}
	for text in invalid_characters {
		if _ := decode(text) {
			assert false, text
		} else {
			assert err.msg().contains('invalid character')
		}
	}
}

fn test_round_trip_every_single_byte() {
	for n in 0 .. 256 {
		data := [u8(n)]!
		// The encoder reads exactly one byte in each case.
		byte := unsafe { (&data[0]).vbytes(data.len) }
		assert decode(encode(byte))! == byte
	}
}

fn test_decode_identifies_invalid_character() {
	for text, expected in {
		'ab{':  'ascii85: invalid character `{`'
		'\x1b': 'ascii85: invalid character 27'
		'\x80': 'ascii85: invalid character 128'
	} {
		if _ := decode(text) {
			assert false
		} else {
			assert err.msg() == expected
		}
	}
}
