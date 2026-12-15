module bytes

fn test_to_valid_utf8() {
	assert to_valid_utf8('abc'.bytes(), ''.bytes()) == 'abc'.bytes()
}

fn test_to_valid_utf8_preserves_valid_sequences() {
	mut raw := []u8{}
	raw << [u8(0x63), 0x61, 0x66, 0xc3, 0xa9, 0xff, 0xe9, 0x9b, 0xaa]
	mut want := []u8{}
	want << [u8(0x63), 0x61, 0x66, 0xc3, 0xa9, u8(`?`), 0xe9, 0x9b, 0xaa]
	assert to_valid_utf8(raw, '?'.bytes()) == want
	assert to_valid_utf8('café'.bytes(), '?'.bytes()) == 'café'.bytes()
}

fn test_to_valid_utf8_replaces_each_invalid_run_once() {
	// adjacent malformed bytes form a single run
	assert to_valid_utf8([u8(0xff), 0xfe], '?'.bytes()) == '?'.bytes()
	// truncated multibyte sequence is a single run
	assert to_valid_utf8([u8(0xe2), 0x82], '?'.bytes()) == '?'.bytes()
	// surrogate encoding is a single run
	assert to_valid_utf8([u8(0xed), 0xa0, 0x80], '?'.bytes()) == '?'.bytes()
	// separate runs each get a replacement
	assert to_valid_utf8([u8(`a`), 0xff, `b`, 0xfe, `c`], '?'.bytes()) == 'a?b?c'.bytes()
	// a genuinely encoded U+FFFD is valid and passes through
	assert to_valid_utf8([u8(0xef), 0xbf, 0xbd], '?'.bytes()) == [u8(0xef), 0xbf, 0xbd]
	// an empty replacement deletes invalid runs
	assert to_valid_utf8([u8(`a`), 0xff, 0xfe, `b`], ''.bytes()) == 'ab'.bytes()
}
