module bytes

fn fixture_peek_bytes(text string) []u8 {
	return unsafe { text.str.vbytes(text.len) }
}

fn test_buffer_peek_does_not_advance() {
	mut b := new_buffer_with_bytes(fixture_peek_bytes('abcdef'))
	assert b.peek(3) == fixture_peek_bytes('abc')
	assert b.peek(3) == fixture_peek_bytes('abc')
	assert b.len() == 6
	assert b.str() == 'abcdef'
	assert b.read_byte()! == `a`
	assert b.peek(3) == fixture_peek_bytes('bcd')
	assert b.len() == 5
}

fn test_buffer_peek_clamps_and_copies() {
	mut b := new_buffer()
	assert b.peek(4) == []u8{}
	b.write_string('hi')
	assert b.peek(10) == fixture_peek_bytes('hi')
	assert b.peek(0) == []u8{}
	assert b.peek(-1) == []u8{}
	mut peeked := b.peek(1)
	peeked[0] = `X`
	assert b.str() == 'hi'
	assert b.read_byte()! == `h`
	assert b.peek(1) == fixture_peek_bytes('i')
}
