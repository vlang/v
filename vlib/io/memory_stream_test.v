module io

import bytes

fn sample_bytes(text string) []u8 {
	return text.bytes().clone()
}

// missing_interfaces returns the unified io interfaces that T does not satisfy
// at compile time; an empty result means full conformance for that type.
fn missing_interfaces[T]() []string {
	mut missing := []string{}
	$if T is Reader {
	} $else {
		missing << 'io.Reader'
	}
	$if T is Writer {
	} $else {
		missing << 'io.Writer'
	}
	$if T is Seeker {
	} $else {
		missing << 'io.Seeker'
	}
	$if T is RandomReader {
	} $else {
		missing << 'io.RandomReader'
	}
	$if T is RandomWriter {
	} $else {
		missing << 'io.RandomWriter'
	}
	$if T is Peeker {
	} $else {
		missing << 'io.Peeker'
	}
	$if T is ByteReader {
	} $else {
		missing << 'io.ByteReader'
	}
	$if T is StringWriter {
	} $else {
		missing << 'io.StringWriter'
	}
	$if T is Closer {
	} $else {
		missing << 'io.Closer'
	}
	$if T is Resetter {
	} $else {
		missing << 'io.Resetter'
	}
	$if T is Sized {
	} $else {
		missing << 'io.Sized'
	}
	$if T is Bytes {
	} $else {
		missing << 'io.Bytes'
	}
	$if T is ReadWriteSeeker {
	} $else {
		missing << 'io.ReadWriteSeeker'
	}
	$if T is ReadWriteSeekCloser {
	} $else {
		missing << 'io.ReadWriteSeekCloser'
	}
	$if T is RandomReadWriter {
	} $else {
		missing << 'io.RandomReadWriter'
	}
	return missing
}

fn test_io_memory_stream_compile_time_conformance() {
	// reset on these readers takes the new data as an argument, so it cannot
	// satisfy io.Resetter; they are also read-only streams.
	expected_reader_missing := ['io.Writer', 'io.RandomWriter', 'io.StringWriter', 'io.Resetter',
		'io.ReadWriteSeeker', 'io.ReadWriteSeekCloser', 'io.RandomReadWriter']
	assert missing_interfaces[StringReader]() == expected_reader_missing
	assert missing_interfaces[BytesReader]() == expected_reader_missing
	assert missing_interfaces[bytes.Reader]() == expected_reader_missing
	assert missing_interfaces[&ByteBuffer]() == []string{}
	assert missing_interfaces[ByteBuffer]() == []string{}
	// bytes.Buffer.write_string returns int, so it cannot satisfy io.StringWriter.
	assert missing_interfaces[bytes.Buffer]() == ['io.StringWriter']

	mut sr := new_string_reader('hello')
	mut rw := ReadWriteSeeker(new_byte_buffer(0))
	assert rw.write(sample_bytes('hi'))! == 2
	rw.seek(0, .start)!
	mut out := []u8{len: 2}
	assert rw.read(mut out)! == 2
	assert out == sample_bytes('hi')
	mut sr_closer := ReadCloser(&sr)
	assert sr_closer.read(mut out)! == 2
	assert out == sample_bytes('he')
}

fn test_string_reader_unified_operations() {
	mut r := new_string_reader('abcdefgh')
	r.seek(2, .start)!
	assert r.peek(3)! == sample_bytes('cde')
	assert r.bytes() == sample_bytes('cdefgh')
	assert r.len() == 6
	assert r.read_byte()! == `c`
	assert r.len() == 5

	mut out := []u8{len: 3}
	// Positions are absolute within the reader's string.
	assert r.read_from(1, mut out)! == 3
	assert out == sample_bytes('bcd')
	assert r.read_from(6, mut out)! == 2
	assert out[0] == `g` && out[1] == `h`
	assert r.read_from(8, mut out)! == 0
	mut empty := []u8{}
	assert r.read_from(0, mut empty)! == 0
	assert r.bytes() == sample_bytes('defgh')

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
	assert r.bytes() == sample_bytes('h')

	mut small := []u8{len: 1}
	assert r.read(mut small)! == 1
	assert small[0] == `h`
	got_err = false
	r.read(mut small) or {
		assert err is Eof
		got_err = true
	}
	assert got_err
	got_err = false
	r.read_byte() or {
		assert err is Eof
		got_err = true
	}
	assert got_err
	got_err = false
	r.peek(1) or {
		got_err = true
	}
	assert got_err, 'expected peek underflow'
	got_err = false
	r.peek(-1) or {
		got_err = true
	}
	assert got_err, 'expected peek underflow for negative n'
	r.close()
	r.close()
	r.seek(0, .start)!
	assert r.bytes() == sample_bytes('abcdefgh')
	r.reset('xyz')
	assert r.bytes() == sample_bytes('xyz')
}

fn test_bytes_reader_unified_operations() {
	mut r := new_bytes_reader(sample_bytes('abcdefgh'))
	r.seek(2, .start)!
	assert r.peek(3)! == sample_bytes('cde')
	assert r.bytes() == sample_bytes('cdefgh')
	assert r.read_byte()! == `c`

	mut out := []u8{len: 3}
	assert r.read_from(4, mut out)! == 3
	assert out == sample_bytes('efg')
	assert r.read_from(8, mut out)! == 0
	assert r.read_from(100, mut out)! == 0
	mut empty := []u8{}
	assert r.read_from(0, mut empty)! == 0
	assert r.bytes() == sample_bytes('defgh')

	r.seek(-1, .end)!
	assert r.read_byte()! == `h`
	mut got_err := false
	r.read(mut out) or {
		assert err is Eof
		got_err = true
	}
	assert got_err
	got_err = false
	r.read_byte() or {
		assert err is Eof
		got_err = true
	}
	assert got_err
	got_err = false
	r.peek(1) or {
		got_err = true
	}
	assert got_err, 'expected peek underflow'
	r.close()
	r.reset(sample_bytes('ab'))
	assert r.bytes() == sample_bytes('ab')
}

fn test_byte_buffer_io_methods() {
	mut b := new_byte_buffer(0)
	mut out := []u8{len: 1}
	mut got_err := false
	b.read(mut out) or {
		assert err is Eof
		got_err = true
	}
	assert got_err
	mut empty := []u8{}
	assert b.read(mut empty)! == 0
	assert b.write(empty)! == 0
	assert b.read_from(0, mut out)! == 0

	// write appends at the end without moving the read cursor.
	assert b.write(sample_bytes('abcdef'))! == 6
	assert b.len() == 6 && b.remaining() == 6
	assert b.bytes() == sample_bytes('abcdef')
	assert b.read(mut out)! == 1
	assert out[0] == `a`
	assert b.remaining() == 5
	assert b.write(sample_bytes('gh'))! == 2
	assert b.bytes() == sample_bytes('abcdefgh')
	assert b.peek(2)! == sample_bytes('bc')
	got_err = false
	b.peek(8) or {
		got_err = true
	}
	assert got_err, 'expected peek underflow for unread bytes'

	mut three := []u8{len: 3}
	assert b.read_from(3, mut three)! == 3
	assert three == sample_bytes('def')
	assert b.read_from(8, mut three)! == 0
	assert b.remaining() == 7

	// seek moves the read cursor over the buffered bytes.
	b.seek(-1, .end)!
	assert b.read(mut out)! == 1
	assert out[0] == `h`
	got_err = false
	b.read(mut out) or {
		assert err is Eof
		got_err = true
	}
	assert got_err
	b.seek(2, .start)!
	assert b.read(mut out)! == 1
	assert out[0] == `c`
	b.seek(-1, .current)!
	assert b.read(mut out)! == 1
	assert out[0] == `c`
	for pos in [i64(-1), i64(9), i64(100)] {
		got_err = false
		b.seek(pos, .start) or {
			got_err = true
		}
		assert got_err, 'expected seek error for ${pos}'
	}
	got_err = false
	b.seek(-10, .current) or {
		got_err = true
	}
	assert got_err, 'expected seek error before start'
	got_err = false
	b.seek(1, .end) or {
		got_err = true
	}
	assert got_err, 'expected seek error past end'

	// write_to overwrites in place, grows at the end, and never moves pos.
	b.seek(1, .start)!
	assert b.write_to(1, sample_bytes('XY'))! == 2
	assert b.bytes() == sample_bytes('aXYdefgh')
	assert b.read(mut out)! == 1
	assert out[0] == `X`
	assert b.write_to(7, sample_bytes('Z!'))! == 2
	assert b.bytes() == sample_bytes('aXYdefgZ!')
	assert b.write_to(0, empty)! == 0
	got_err = false
	b.write_to(100, sample_bytes('!')) or {
		got_err = true
	}
	assert got_err, 'expected write_to error past the end'
	assert b.bytes() == sample_bytes('aXYdefgZ!')

	// The existing get_*/put_*/flip/compact/clear methods still work.
	b.flip()
	assert b.get_u8()! == `a`
	b.compact()
	assert b.bytes() == sample_bytes('XYdefgZ!')
	b.reset()
	assert b.len() == 0 && b.remaining() == 0
	b.close()
	b.close()

	// ByteBuffer also works with view-based io helpers through the Reader interface.
	mut iface_reader := ReadWriteSeeker(new_byte_buffer(0))
	iface_reader.write(sample_bytes('xyz'))!
	iface_reader.seek(0, .start)!
	mut filled := []u8{len: 3}
	read_full(mut iface_reader, mut filled)!
	assert filled == sample_bytes('xyz')
}

fn test_cross_type_equivalence() {
	data := sample_bytes('abcdef')
	mut bb := bytes.new_buffer_with_bytes(data)
	mut br := bytes.new_reader(data)
	mut ibr := new_bytes_reader(data)
	mut isr := new_string_reader('abcdef')
	mut ibuf := new_byte_buffer(0)
	ibuf.put_bytes(data)
	ibuf.flip()

	// Initial state.
	assert bb.bytes() == data && br.bytes() == data && ibr.bytes() == data
	assert isr.bytes() == data && ibuf.bytes() == data
	assert bb.len() == 6 && br.len() == 6 && ibr.len() == 6 && isr.len() == 6 && ibuf.remaining() == 6

	// peek and positioned read_from agree on fresh streams (where absolute and
	// unread-window offsets coincide).
	assert bb.peek(2)! == br.peek(2)!
	assert bb.peek(2)! == ibr.peek(2)!
	assert bb.peek(2)! == isr.peek(2)!
	assert bb.peek(2)! == ibuf.peek(2)!
	mut out1 := []u8{len: 3}
	mut out2 := []u8{len: 3}
	mut out3 := []u8{len: 3}
	mut out4 := []u8{len: 3}
	mut out5 := []u8{len: 3}
	n1 := bb.read_from(1, mut out1)!
	n2 := br.read_from(1, mut out2)!
	n3 := ibr.read_from(1, mut out3)!
	n4 := isr.read_from(1, mut out4)!
	n5 := ibuf.read_from(1, mut out5)!
	assert n1 == 3 && n1 == n2 && n1 == n3 && n1 == n4 && n1 == n5
	assert out1 == sample_bytes('bcd') && out2 == out1 && out3 == out1 && out4 == out1 && out5 == out1
	assert bb.read_from(6, mut out1)! == 0
	assert br.read_from(6, mut out2)! == 0
	assert ibr.read_from(6, mut out3)! == 0
	assert isr.read_from(6, mut out4)! == 0
	assert ibuf.read_from(6, mut out5)! == 0

	// Sequential read_byte agrees and keeps the cursors in sync.
	b0 := bb.read_byte()!
	r0 := br.read_byte()!
	i0 := ibr.read_byte()!
	s0 := isr.read_byte()!
	q0 := ibuf.get_u8()!
	assert b0 == `a` && b0 == r0 && b0 == i0 && b0 == s0 && b0 == q0
	assert bb.peek(2)! == br.peek(2)!
	assert bb.peek(2)! == ibr.peek(2)!
	assert bb.peek(2)! == isr.peek(2)!
	assert bb.peek(2)! == ibuf.peek(2)!
	assert bb.len() == 5 && br.len() == 5 && ibr.len() == 5 && isr.len() == 5 && ibuf.remaining() == 5
	assert bb.bytes() == br.bytes() && br.bytes() == ibr.bytes() && ibr.bytes() == isr.bytes()
	assert bb.bytes() == sample_bytes('bcdef')
	// ByteBuffer.bytes exposes all buffered bytes; its unread suffix matches.
	assert ibuf.bytes() == sample_bytes('abcdef')
	assert ibuf.buf[ibuf.pos..] == sample_bytes('bcdef')

	// Cursor-relative and end-relative seeking agrees across all five types.
	bb.seek(2, .current)!
	br.seek(2, .current)!
	ibr.seek(2, .current)!
	isr.seek(2, .current)!
	ibuf.seek(2, .current)!
	assert bb.read_byte()! == `d`
	assert br.read_byte()! == `d`
	assert ibr.read_byte()! == `d`
	assert isr.read_byte()! == `d`
	assert ibuf.get_u8()! == `d`
	bb.seek(-1, .end)!
	br.seek(-1, .end)!
	ibr.seek(-1, .end)!
	isr.seek(-1, .end)!
	ibuf.seek(-1, .end)!
	assert bb.read_byte()! == `f`
	assert br.read_byte()! == `f`
	assert ibr.read_byte()! == `f`
	assert isr.read_byte()! == `f`
	assert ibuf.get_u8()! == `f`
	assert bb.len() == 0 && br.len() == 0 && ibr.len() == 0 && isr.len() == 0 && ibuf.remaining() == 0

	// EOF and empty-buffer behaviour agree.
	bb.seek(0, .end)!
	br.seek(0, .end)!
	ibr.seek(0, .end)!
	isr.seek(0, .end)!
	ibuf.seek(0, .end)!
	mut one := []u8{len: 1}
	mut zero := []u8{}
	assert bb.read(mut zero)! == 0
	assert br.read(mut zero)! == 0
	assert ibr.read(mut zero)! == 0
	assert isr.read(mut zero)! == 0
	assert ibuf.read(mut zero)! == 0
	mut got_err := false
	bb.read(mut one) or {
		assert err is Eof
		got_err = true
	}
	assert got_err
	got_err = false
	br.read(mut one) or {
		assert err is Eof
		got_err = true
	}
	assert got_err
	got_err = false
	ibr.read(mut one) or {
		assert err is Eof
		got_err = true
	}
	assert got_err
	got_err = false
	isr.read(mut one) or {
		assert err is Eof
		got_err = true
	}
	assert got_err
	got_err = false
	ibuf.read(mut one) or {
		assert err is Eof
		got_err = true
	}
	assert got_err

	// close is a no-op on every in-memory stream.
	bb.close()
	br.close()
	ibr.close()
	isr.close()
	ibuf.close()
	assert bb.len() == 0 && br.len() == 0 && ibr.len() == 0 && isr.len() == 0 && ibuf.remaining() == 0
	// The four absolute-seek readers can rewind to the start of their data.
	br.seek(0, .start)!
	ibr.seek(0, .start)!
	isr.seek(0, .start)!
	ibuf.rewind()
	assert br.bytes() == data && ibr.bytes() == data && isr.bytes() == data
	assert ibuf.remaining() == 6
	// bytes.Buffer's offsets are relative to its unread window (which was
	// reclaimed by advance), so .start is its current empty unread window.
	bb.seek(0, .start)!
	assert bb.len() == 0
}
