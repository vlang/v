// Tests for the wide character helpers in wchar.c.v.
module wchar

fn test_character_str() {
	assert from_rune(`V`).str() == 'V'
	assert from_rune(0).str() == '\x00'
}

fn test_length_in_bytes() {
	p := from_string('abc')
	defer {
		unsafe { free(p) }
	}
	assert unsafe { length_in_characters(p) } == 3
	assert unsafe { length_in_bytes(p) } == 3 * int(sizeof(Character))
	$if windows {
		assert unsafe { length_in_bytes(p) } == 6
	}
}
