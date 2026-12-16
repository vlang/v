module bytes

import io

fn write_all(mut w io.Writer, s string) !int {
	return w.write(s.bytes())!
}

fn test_buffer_write_read() {
	mut b := new_buffer()
	b.write_string('hello')
	assert b.str() == 'hello'
	assert b.len() == 5
	mut buf := []u8{len: 3}
	n := b.read(mut buf)!
	assert n == 3
	assert buf.bytestr() == 'hel'
	assert b.str() == 'lo'
	b.reset()
	assert b.len() == 0
}

fn test_buffer_read_reports_eof_when_empty() {
	mut b := new_buffer_with_bytes('ab'.bytes())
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
	mut b := new_buffer_with_bytes('abcdef'.bytes())
	assert b.read_byte()! == `a`
	b.write_byte(`g`)
	assert b.bytes() == 'bcdefg'.bytes()
	mut p := []u8{len: 3}
	assert b.read(mut p)! == 3
	assert p.bytestr() == 'bcd'
	assert b.write('hi'.bytes())! == 2
	assert b.str() == 'efghi'
	assert b.read_byte()! == `e`
	b.reset()
	assert b.write_string('x') == 1
	assert b.read_byte()! == `x`
	b.write_byte(`y`)
	assert b.str() == 'y'
}

fn test_reader() {
	mut r := new_reader('hello'.bytes())
	mut buf := []u8{len: 3}
	n := r.read(mut buf)!
	assert n == 3
	assert buf.bytestr() == 'hel'
	assert r.len() == 2
	r.reset('world'.bytes())
	assert r.len() == 5
}

fn test_reader_reports_eof_when_exhausted() {
	mut r := new_reader('ab'.bytes())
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
	mut m := io.multi_reader([io.Reader(new_reader('a'.bytes())), io.Reader(new_reader('b'.bytes()))])
	data := io.read_all(io.ReadAllConfig{ reader: m })!
	assert data.bytestr() == 'ab'
}
