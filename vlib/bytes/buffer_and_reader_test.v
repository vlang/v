module bytes

import io

fn fixture_bytes(text string) []u8 {
	// Only borrow static strings for read-only inputs and comparisons.
	return unsafe { text.str.vbytes(text.len) }
}

fn write_all(mut w io.Writer, s string) !int {
	return w.write(fixture_bytes(s))!
}

fn test_buffer_write_read() {
	mut b := new_buffer()
	b.write_string('hello')
	assert b.str() == 'hello'
	assert b.len() == 5
	mut buf := []u8{len: 3}
	n := b.read(mut buf)!
	assert n == 3
	assert buf == fixture_bytes('hel')
	assert b.str() == 'lo'
	b.reset()
	assert b.len() == 0
}

fn test_buffer_read_reports_eof_when_empty() {
	mut b := new_buffer_with_bytes(fixture_bytes('ab'))
	mut buf := []u8{len: 1}
	assert b.read(mut buf)! == 1
	assert buf[0] == `a`
	assert b.read(mut buf)! == 1
	assert buf[0] == `b`
	b.read(mut buf) or {
		assert err is io.Eof
		return
	}
	assert false, 'expected io.Eof after Buffer is drained'
}

fn test_buffer_write_accepts_writer_param() {
	mut b := new_buffer()
	n := write_all(mut b, 'hello')!
	assert n == 5
	assert b.str() == 'hello'
}

fn test_partial_reads_interleaved_with_writes_and_reset() {
	mut b := new_buffer_with_bytes(fixture_bytes('abcdef'))
	assert b.read_byte()! == `a`
	b.write_byte(`g`)
	assert b.bytes() == fixture_bytes('bcdefg')
	mut p := []u8{len: 3}
	assert b.read(mut p)! == 3
	assert p == fixture_bytes('bcd')
	assert b.write(fixture_bytes('hi'))! == 2
	assert b.str() == 'efghi'
	assert b.read_byte()! == `e`
	b.reset()
	assert b.write_string('x') == 1
	assert b.read_byte()! == `x`
	b.write_byte(`y`)
	assert b.str() == 'y'
}

fn test_reader() {
	mut r := new_reader(fixture_bytes('hello'))
	mut buf := []u8{len: 3}
	n := r.read(mut buf)!
	assert n == 3
	assert buf == fixture_bytes('hel')
	assert r.len() == 2
	r.reset(fixture_bytes('world'))
	assert r.len() == 5
}

fn test_reader_reports_eof_when_exhausted() {
	mut r := new_reader(fixture_bytes('ab'))
	mut buf := []u8{len: 1}
	assert r.read(mut buf)! == 1
	assert buf[0] == `a`
	assert r.read(mut buf)! == 1
	assert buf[0] == `b`
	r.read(mut buf) or {
		assert err is io.Eof
		return
	}
	assert false, 'expected io.Eof after Reader is exhausted'
}

fn test_reader_composes_with_multi_reader_and_read_all() {
	mut m := io.multi_reader([io.Reader(new_reader(fixture_bytes('a'))),
		io.Reader(new_reader(fixture_bytes('b')))])
	data := io.read_all(io.ReadAllConfig{ reader: m })!
	assert data == fixture_bytes('ab')
}

fn test_to_valid_utf8() {
	assert to_valid_utf8(fixture_bytes('abc'), []u8{}) == fixture_bytes('abc')
}

fn test_to_valid_utf8_preserves_valid_sequences() {
	replacement := fixture_bytes('?')
	raw := [u8(0x63), 0x61, 0x66, 0xc3, 0xa9, 0xff, 0xe9, 0x9b, 0xaa]
	want := [u8(0x63), 0x61, 0x66, 0xc3, 0xa9, u8(`?`), 0xe9, 0x9b, 0xaa]
	assert to_valid_utf8(raw, replacement) == want
	assert to_valid_utf8(fixture_bytes('café'), replacement) == fixture_bytes('café')
}

fn test_to_valid_utf8_replaces_each_invalid_run_once() {
	replacement := fixture_bytes('?')
	// adjacent malformed bytes form a single run
	assert to_valid_utf8([u8(0xff), 0xfe], replacement) == replacement
	// truncated multibyte sequence is a single run
	assert to_valid_utf8([u8(0xe2), 0x82], replacement) == replacement
	// surrogate encoding is a single run
	assert to_valid_utf8([u8(0xed), 0xa0, 0x80], replacement) == replacement
	// separate runs each get a replacement
	assert to_valid_utf8([u8(`a`), 0xff, `b`, 0xfe, `c`], replacement) == fixture_bytes('a?b?c')
	// a genuinely encoded U+FFFD is valid and passes through
	assert to_valid_utf8([u8(0xef), 0xbf, 0xbd], replacement) == [u8(0xef), 0xbf, 0xbd]
	// an empty replacement deletes invalid runs
	assert to_valid_utf8([u8(`a`), 0xff, 0xfe, `b`], []u8{}) == fixture_bytes('ab')
}
