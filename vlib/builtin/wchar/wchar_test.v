import builtin.wchar

const little_serial_number = [u16(67), 0, 76, 0, 52, 0, 54, 0, 73, 0, 49, 0, 65, 0, 48, 0, 48,
	0, 54, 0, 52, 0, 57, 0, 0, 0, 0]
const big_serial_number = [u16(0), 67, 0, 76, 0, 52, 0, 54, 0, 73, 0, 49, 0, 65, 0, 48, 0, 48,
	0, 54, 0, 52, 0, 57, 0, 0, 0, 0]

const wide_serial_number_windows = little_serial_number.map(u8(it))

const swide_serial_number = 'CL46I1A00649'

fn test_from_to_rune() {
	for r in swide_serial_number.runes() {
		c := wchar.from_rune(r)
		assert c.to_rune() == r
	}
	assert wchar.from_rune(0).to_rune() == 0
}

fn test_to_string() {
	mut p := voidptr(little_serial_number.data)
	$if big_endian {
		p = big_serial_number.data
	}
	$if windows {
		p = wide_serial_number_windows.data
	}
	assert unsafe { wchar.length_in_characters(p) } == swide_serial_number.len
	s := unsafe { wchar.to_string(p) }
	dump(s)
	assert s == swide_serial_number
}

fn test_from_string() {
	x := wchar.from_string(swide_serial_number)
	assert unsafe { x[0] } == wchar.from_rune(`C`)
	assert unsafe { x[1] } == wchar.from_rune(`L`)
	assert unsafe { x[2] } == wchar.from_rune(`4`)
	assert unsafe { x[11] } == wchar.from_rune(`9`)
	assert unsafe { x[12] } == wchar.zero
}

// A C.wchar_t is an UTF-16 code unit on windows, and a whole code point elsewhere.
fn test_to_string_keeps_a_character_above_the_basic_multilingual_plane() {
	$if windows {
		units := [u16(`a`), 0xd83d, 0xde00, u16(`b`), 0]
		assert unsafe { wchar.to_string(units.data) } == 'a😀b'
		assert unsafe { wchar.to_string2(units.data, 4) } == 'a😀b'
		// a pair at the end of the input
		assert unsafe { wchar.to_string2(units.data, 3) }.bytes().hex() == '61f09f9880'
		// The low surrogate is outside of the given length: the high one is unpaired,
		// and is kept in its 3 byte form, like string_from_wide2 does.
		assert unsafe { wchar.to_string2(units.data, 2) }.bytes().hex() == '61eda0bd'
		reversed := [u16(0xde00), 0xd83d, 0]
		assert unsafe { wchar.to_string(reversed.data) }.bytes().hex() == 'edb880eda0bd'
	} $else {
		p := wchar.from_string('a😀b')
		assert unsafe { wchar.length_in_characters(p) } == 3
		assert unsafe { wchar.to_string(p) } == 'a😀b'
		assert unsafe { wchar.to_string2(p, 2) } == 'a😀'
	}
}

fn test_to_string_keeps_text_of_the_basic_multilingual_plane() {
	for text in ['', 'abc 123', 'Проба', 'é € 中文 한국어'] {
		p := wchar.from_string(text)
		assert unsafe { wchar.to_string(p) } == text
		assert unsafe { wchar.to_string2(p, text.runes().len) } == text
	}
}
