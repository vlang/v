module bytes

fn test_cut() {
	before, after, found := cut('a,b,c'.bytes(), ','.bytes())
	assert found
	assert before.bytestr() == 'a'
	assert after.bytestr() == 'b,c'
	b2, a2, f2 := cut('abc'.bytes(), 'z'.bytes())
	assert !f2
	assert b2.bytestr() == 'abc'
	assert a2.len == 0
}

fn test_cut_prefix() {
	s, ok := cut_prefix('foobar'.bytes(), 'foo'.bytes())
	assert ok
	assert s.bytestr() == 'bar'
	s2, ok2 := cut_prefix('foobar'.bytes(), 'baz'.bytes())
	assert !ok2
	assert s2.bytestr() == 'foobar'
}

fn test_cut_suffix() {
	s, ok := cut_suffix('foobar'.bytes(), 'bar'.bytes())
	assert ok
	assert s.bytestr() == 'foo'
	s2, ok2 := cut_suffix('foobar'.bytes(), 'baz'.bytes())
	assert !ok2
	assert s2.bytestr() == 'foobar'
}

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

fn test_split_after() {
	parts := split_after('a,b,'.bytes(), ','.bytes())
	assert parts.len == 2
}

fn test_split_after_adjacent_separators_and_final_fragment() {
	assert split_after('::::ab'.bytes(), '::'.bytes()) == ['::'.bytes(), '::'.bytes(), 'ab'.bytes()]
	assert split_after('ab'.bytes(), []u8{}) == ['ab'.bytes()]
	assert split_after([]u8{}, ','.bytes()).len == 0
}
