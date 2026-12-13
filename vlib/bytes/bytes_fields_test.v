module bytes

fn test_fields() {
	assert fields('  a b  c '.bytes()) == ['a'.bytes(), 'b'.bytes(), 'c'.bytes()]
	assert fields(''.bytes()) == [][]u8{}
	assert fields('   '.bytes()) == [][]u8{}
}

fn test_fields_is_ascii_only() {
	// 0x85 and 0xA0 are treated as whitespace by u8.is_space, but they occur
	// inside UTF-8 sequences: splitting on them would break a rune apart.
	nbsp := [u8(`a`), 0xc2, 0xa0, u8(`b`)]
	assert fields(nbsp) == [nbsp]
	line_sep := [u8(`a`), 0xe2, 0x80, 0xa8, u8(`b`)]
	assert fields(line_sep) == [line_sep]
	// Every ASCII whitespace byte still separates.
	ws := [u8(`a`), 0x0b, u8(`b`), 0x0c, u8(`c`), `\r`, `\n`, u8(`d`)]
	assert fields(ws).map(it.bytestr()) == ['a', 'b', 'c', 'd']
}
