module bytes

import io

fn fixture(text string) []u8 {
	return text.bytes().clone()
}

// missing_interfaces returns the unified io interfaces that T does not satisfy
// at compile time; an empty result means full conformance for that type.
fn missing_interfaces[T]() []string {
	mut missing := []string{}
	$if T is io.Reader {
	} $else {
		missing << 'io.Reader'
	}
	$if T is io.Writer {
	} $else {
		missing << 'io.Writer'
	}
	$if T is io.Seeker {
	} $else {
		missing << 'io.Seeker'
	}
	$if T is io.RandomReader {
	} $else {
		missing << 'io.RandomReader'
	}
	$if T is io.RandomWriter {
	} $else {
		missing << 'io.RandomWriter'
	}
	$if T is io.Peeker {
	} $else {
		missing << 'io.Peeker'
	}
	$if T is io.ByteReader {
	} $else {
		missing << 'io.ByteReader'
	}
	$if T is io.StringWriter {
	} $else {
		missing << 'io.StringWriter'
	}
	$if T is io.Closer {
	} $else {
		missing << 'io.Closer'
	}
	$if T is io.Resetter {
	} $else {
		missing << 'io.Resetter'
	}
	$if T is io.Sized {
	} $else {
		missing << 'io.Sized'
	}
	$if T is io.Bytes {
	} $else {
		missing << 'io.Bytes'
	}
	$if T is io.ReadWriteSeeker {
	} $else {
		missing << 'io.ReadWriteSeeker'
	}
	$if T is io.ReadWriteSeekCloser {
	} $else {
		missing << 'io.ReadWriteSeekCloser'
	}
	$if T is io.RandomReadWriter {
	} $else {
		missing << 'io.RandomReadWriter'
	}
	return missing
}

fn test_memory_stream_compile_time_conformance() {
	// bytes.Buffer.write_string returns int, so it cannot satisfy io.StringWriter
	// without breaking its existing signature.
	assert missing_interfaces[Buffer]() == ['io.StringWriter']
	// bytes.Reader.reset takes new data, so it cannot satisfy io.Resetter;
	// it is also a read-only stream without the writer interfaces.
	assert missing_interfaces[Reader]() == ['io.Writer', 'io.RandomWriter', 'io.StringWriter',
		'io.Resetter', 'io.ReadWriteSeeker', 'io.ReadWriteSeekCloser', 'io.RandomReadWriter']

	mut b := new_buffer()
	mut writer := io.Writer(&b)
	assert writer.write(fixture('hi'))! == 2
	mut seeker := io.Seeker(&b)
	seeker.seek(1, .start)!
	mut rr := io.RandomReader(&b)
	mut out := []u8{len: 1}
	assert rr.read_from(0, mut out)! == 1
	assert out == fixture('i')
	mut peeker := io.Peeker(&b)
	assert peeker.peek(1)! == fixture('i')
	mut closer := io.Closer(&b)
	closer.close()

	mut r := new_reader(fixture('hi'))
	mut read_closer := io.ReadCloser(&r)
	assert read_closer.read(mut out)! == 1
	assert out == fixture('h')
	assert r.len() == 1
	mut byte_reader := io.ByteReader(&r)
	assert byte_reader.read_byte()! == `i`
	assert r.len() == 0
}

fn test_buffer_seek_modes_and_bounds() {
	mut b := new_buffer_with_bytes(fixture('abcdefgh'))
	b.seek(2, .start)!
	assert b.read_byte()! == `c`
	assert b.len() == 5
	b.seek(1, .current)!
	assert b.read_byte()! == `e`
	b.seek(-2, .end)!
	assert b.read_byte()! == `g`
	b.seek(1, .start)!
	assert b.len() == 0
	assert b.str() == ''

	mut got_err := false
	for pos in [i64(-1), i64(2), i64(100)] {
		got_err = false
		b.seek(pos, .start) or {
			got_err = true
		}
		assert got_err, 'expected seek error for ${pos} from .start'
	}
	got_err = false
	b.seek(-1, .current) or {
		got_err = true
	}
	assert got_err, 'expected seek error before the unread window from .current'
	got_err = false
	b.seek(1, .end) or {
		got_err = true
	}
	assert got_err, 'expected seek error past end from .end'
	// Once the unread window is drained, .start stays at its end.
	b.seek(0, .start)!
	assert b.len() == 0
	b.close()
	b.close()
	assert b.len() == 0
}

fn test_buffer_read_from_and_write_to_are_positioned() {
	mut b := new_buffer_with_bytes(fixture('abcdef'))
	assert b.read_byte()! == `a`

	mut out := []u8{len: 3}
	// Positions are relative to the unread window ('bcdef').
	assert b.read_from(1, mut out)! == 3
	assert out == fixture('cde')
	assert b.read_from(4, mut out)! == 1
	assert out[0] == `f`
	assert b.read_from(5, mut out)! == 0
	assert b.read_from(100, mut out)! == 0
	mut empty := []u8{}
	assert b.read_from(0, mut empty)! == 0
	// Positioned reads must not move the sequential cursor.
	assert b.read_byte()! == `b`

	// Unread window is now 'cdef'; offset 1 is 'd','e'.
	assert b.write_to(1, fixture('XY'))! == 2
	assert b.bytes() == fixture('cXYf')
	assert b.read_byte()! == `c`
	// Advance compacted the consumed prefix; unread is 'XYf'.
	// Writing at the current end grows the buffer.
	assert b.write_to(3, fixture('ZZ'))! == 2
	assert b.bytes() == fixture('XYfZZ')
	assert b.write_to(0, empty)! == 0
	mut got_err := false
	b.write_to(100, fixture('!')) or {
		got_err = true
	}
	assert got_err, 'expected write_to error past the end'
	assert b.bytes() == fixture('XYfZZ')
}

fn test_buffer_peek_and_eof_behaviour() {
	mut empty := new_buffer()
	mut out := []u8{len: 1}
	mut got_err := false
	empty.read(mut out) or {
		assert err is io.Eof
		got_err = true
	}
	assert got_err
	got_err = false
	empty.read_byte() or {
		assert err is io.Eof
		got_err = true
	}
	assert got_err
	assert empty.read_from(0, mut out)! == 0
	assert empty.peek(0)!.len == 0
	got_err = false
	empty.peek(1) or {
		got_err = true
	}
	assert got_err, 'expected peek underflow on empty buffer'
	assert empty.write_to(0, fixture('ab'))! == 2
	assert empty.bytes() == fixture('ab')

	mut b := new_buffer_with_bytes(fixture('abc'))
	mut peeked := b.peek(2)!
	assert peeked == fixture('ab')
	peeked[0] = `Z`
	assert b.bytes() == fixture('abc')
	assert b.peek(3)! == fixture('abc')
	got_err = false
	b.peek(4) or {
		got_err = true
	}
	assert got_err, 'expected peek underflow'
	got_err = false
	b.peek(-1) or {
		got_err = true
	}
	assert got_err, 'expected peek underflow for negative n'

	// Sequential reads must fill caller storage even when passed as an unsafe view.
	mut dst := []u8{len: 3}
	io.read_full(mut b, mut dst)!
	assert dst == fixture('abc')
	got_err = false
	b.read(mut out) or {
		assert err is io.Eof
		got_err = true
	}
	assert got_err
	b.close()
}

fn test_reader_unified_operations() {
	mut r := new_reader(fixture('abcdefgh'))
	r.seek(2, .start)!
	assert r.peek(3)! == fixture('cde')
	assert r.bytes() == fixture('cdefgh')
	assert r.read_byte()! == `c`
	assert r.len() == 5

	mut out := []u8{len: 3}
	// Positions are absolute within the reader's data.
	assert r.read_from(1, mut out)! == 3
	assert out == fixture('bcd')
	assert r.read_from(7, mut out)! == 1
	assert out[0] == `h`
	assert r.read_from(8, mut out)! == 0
	mut empty := []u8{}
	assert r.read_from(0, mut empty)! == 0
	assert r.bytes() == fixture('defgh')

	r.seek(-1, .current)!
	assert r.read_byte()! == `c`
	r.seek(-2, .end)!
	assert r.read_byte()! == `g`
	mut got_err := false
	for pos in [i64(-1), i64(9), i64(100)] {
		got_err = false
		r.seek(pos, .start) or {
			got_err = true
		}
		assert got_err, 'expected seek error for ${pos}'
	}
	got_err = false
	r.seek(-10, .current) or {
		got_err = true
	}
	assert got_err, 'expected seek error before start'
	got_err = false
	r.seek(1, .end) or {
		got_err = true
	}
	assert got_err, 'expected seek error past end'
	assert r.bytes() == fixture('h')

	mut small := []u8{len: 1}
	assert r.read(mut small)! == 1
	assert small[0] == `h`
	got_err = false
	r.read(mut small) or {
		assert err is io.Eof
		got_err = true
	}
	assert got_err
	got_err = false
	r.read_byte() or {
		assert err is io.Eof
		got_err = true
	}
	assert got_err
	got_err = false
	r.peek(1) or {
		got_err = true
	}
	assert got_err, 'expected peek underflow'
	r.close()
	r.close()
	r.seek(0, .start)!
	assert r.bytes() == fixture('abcdefgh')
	r.reset(fixture('xyz'))
	assert r.bytes() == fixture('xyz')
}
