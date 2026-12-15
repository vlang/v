module io

// Distinct bytes make a read from the wrong offset visible.
const reader_input = [u8(0), 255, 1, 128, 2, 127, 3, 126, 4, 125, 5, 124, 6, 123, 7, 122]
const short_reader_input = 'abc'.bytes()

struct ArrayReader {
	a []u8
mut:
	i int
}

fn new_array_reader(a []u8) &ArrayReader {
	return &ArrayReader{
		a: a
	}
}

fn (mut r ArrayReader) read(mut buf []u8) !int {
	read := copy_bytes(mut buf, r.a[r.i..])
	r.i += read
	return read
}

fn new_array_buffered_reader(a []u8, cap ?int) &BufferedReader {
	r := new_array_reader(a)
	if c := cap {
		return new_buffered_reader(reader: r, cap: c)
	}
	return new_buffered_reader(reader: r)
}

fn test_read_basic() {
	data := reader_input
	mut br := new_array_buffered_reader(data)
	mut res := []u8{len: 16}
	r := br.read(mut res)!
	assert r == 16
	for i, _ in res {
		assert data[i] == res[i]
	}
}

fn test_empty() {
	data := []u8{}
	mut br := new_array_buffered_reader(data, 32)
	mut res := []u8{len: 16}
	br.read(mut res) or { assert err is Eof }
}

fn test_peek_basic() {
	data := reader_input
	mut br := new_array_buffered_reader(data, 32)
	mut p := br.peek(4)!
	for i, _ in p {
		assert data[i] == p[i]
	}

	mut read := []u8{len: 2}
	br.read(mut read)!

	p = br.peek(4)!
	for i, _ in p {
		assert data[i + 2] == p[i]
	}
}

fn test_peek_does_not_advance_offset() {
	data := reader_input
	mut br := new_array_buffered_reader(data, 32)
	p := br.peek(8)!
	for i, _ in p {
		assert data[i] == p[i]
	}
	mut res := []u8{len: 8}
	r := br.read(mut res)!
	assert r == 8
	for i, _ in res {
		assert data[i] == res[i]
	}
}

fn test_buffered_counts_only_unread_bytes_already_in_memory() {
	mut reader := new_array_buffered_reader('abcdef'.bytes(), 4)
	defer { reader.free() }
	assert reader.buffered() == 0
	assert reader.peek(2)!.bytestr() == 'ab'
	assert reader.buffered() == 4
	mut buf := []u8{len: 2}
	assert reader.read(mut buf)! == 2
	assert reader.buffered() == 2
	assert reader.read(mut buf)! == 2
	assert reader.buffered() == 0
	assert reader.read(mut buf)! == 2
	assert buf.bytestr() == 'ef'
}

fn test_peek_refill_buffer() {
	data := reader_input
	mut br := new_array_buffered_reader(data, 6)
	mut p := br.peek(4)!
	for i, _ in p {
		assert data[i] == p[i]
	}

	mut read := []u8{len: 4}
	br.read(mut read)!

	p = br.peek(4)!
	for i, _ in p {
		assert data[i + 4] == p[i]
	}
}

fn test_peek_reaches_eof() {
	data := reader_input[..8]
	mut br := new_array_buffered_reader(data, 6)
	mut res := []u8{len: 4}
	br.read(mut res)!

	p := br.peek(4)! // offset now at 4, buffer has 2 bytes, need to read source for more
	assert p.len == 4

	r := br.read(mut res)!
	assert r == 4
	br.read(mut res) or { assert err is Eof }
}

fn test_peek_too_many_bytes() {
	data := reader_input[..8]
	mut br := new_array_buffered_reader(data, 32)
	mut p := br.peek(16)!
	assert p.len == 8
	for i, _ in p {
		assert data[i] == p[i]
	}
}

fn test_peek_repeated() {
	data := reader_input[..8]
	mut br := new_array_buffered_reader(data, 32)
	for j := 0; j < 8; j++ {
		mut p := br.peek(6)!
		assert p.len == 6
		for i, _ in p {
			assert data[i] == p[i]
		}
	}

	mut res := []u8{len: 8}
	r := br.read(mut res)!
	assert r == 8
	for i, _ in res {
		assert data[i] == res[i]
	}
}

fn test_peek_zero_and_negative() {
	data := reader_input[..8]
	mut br := new_array_buffered_reader(data, 32)
	p := br.peek(0)!
	assert p.len == 0
	br.peek(-1) or { assert true }
}

fn test_peek_does_not_advance_total_read() {
	data := reader_input[..8]
	mut br := new_array_buffered_reader(data, 32)
	br.peek(4)!
	assert br.total_read == 0
	mut res := []u8{len: 4}
	br.read(mut res)!
	assert br.total_read == 4
	br.peek(4)!
	assert br.total_read == 4
}

struct OneByteReader {
	a []u8
mut:
	i int
}

fn new_one_byte_reader(a []u8) &OneByteReader {
	return &OneByteReader{
		a: a
	}
}

fn new_one_byte_buffered_reader(a []u8, cap ?int) &BufferedReader {
	r := new_one_byte_reader(a)
	if c := cap {
		return new_buffered_reader(reader: r, cap: c)
	}
	return new_buffered_reader(reader: r)
}

fn (mut r OneByteReader) read(mut buf []u8) !int {
	if r.i == r.a.len {
		return Eof{}
	}
	read := copy_bytes(mut buf, r.a[r.i..r.i + 1])
	r.i++
	return read
}

fn test_peek_zero_bytes() {
	data := reader_input[..4]
	mut br := new_one_byte_buffered_reader(data, 32)
	mut p := br.peek(0)!
	assert p.len == 0

	p = br.peek(0)!
	assert p.len == 0

	p = br.peek(1)!
	assert p.len == 1

	p = br.peek(0)!
	assert p.len == 0
}

fn test_read_refills_buffer() {
	data := short_reader_input
	mut br := new_one_byte_buffered_reader(data, 32)
	mut res := []u8{len: 4}
	// read refills the empty buffer from the underlying reader with a single
	// fill, then returns what that fill produced. The OneByteReader yields one
	// byte per read, so read returns 1 byte here, not the whole input: per the
	// Reader interface, read returns *up to* buf.len bytes and callers loop.
	read := br.read(mut res)!
	assert read == 1
	for i := 0; i < read; i++ {
		assert data[i] == res[i]
	}
}

fn test_peek_refills_buffer() {
	data := short_reader_input
	mut br := new_one_byte_buffered_reader(data, 32)
	p := br.peek(4)!
	assert p.len == 3

	mut res := []u8{len: 4}
	read := br.read(mut res)!
	assert read == data.len
	for i := 0; i < read; i++ {
		assert data[i] == res[i]
	}
}

fn test_read_handles_eof_with_unread_data() {
	data := reader_input[..8]
	mut br := new_one_byte_buffered_reader(data, 16)
	mut p := br.peek(10)!
	assert p.len == 8

	p = br.peek(8)!
	assert p.len == 8

	mut res := []u8{len: 10}
	mut read := br.read(mut res)!
	assert read == 8

	br.read(mut res) or { assert err is Eof }
}

fn test_read_line_handles_eof_with_unread_data() {
	// Keep the payload delimiter-free; random bytes can contain `\n` and make
	// read_line correctly return a shorter first line.
	data := 'abcdefgh\n'.bytes()
	mut br := new_one_byte_buffered_reader(data, 16)
	mut p := br.peek(10)!
	assert p.len == 9

	p = br.peek(9)!
	assert p.len == 9

	line := br.read_line()!
	assert line.len == 8 // read_line return doesn't include \n

	br.read_line() or { assert err is Eof }
}

fn test_read_line_respects_max_len() {
	mut within := new_one_byte_buffered_reader('1234\r\n'.bytes(), 8)
	assert within.read_line(max_len: 4)! == '1234'

	mut over := new_one_byte_buffered_reader('12345\n'.bytes(), 8)
	if _ := over.read_line(max_len: 4) {
		assert false, 'read_line accepted a line above max_len'
	} else {
		assert err is ReadLineLimitError
	}

	mut eof := new_one_byte_buffered_reader('12345'.bytes(), 8)
	if _ := eof.read_line(max_len: 4) {
		assert false, 'read_line accepted an unterminated line above max_len'
	} else {
		assert err is ReadLineLimitError
	}
}

// https://github.com/vlang/v/pull/27928#issuecomment-5079703057
struct EofAfterDataReader {
	data []u8
mut:
	offset int
}

fn (mut r EofAfterDataReader) read(mut buf []u8) !int {
	if r.offset >= r.data.len {
		return Eof{}
	}
	n := copy_bytes(mut buf, r.data[r.offset..])
	r.offset += n
	return n
}

fn test_peek_does_not_return_stale_bytes() {
	mut source := &EofAfterDataReader{
		data: short_reader_input
	}
	mut reader := new_buffered_reader(reader: source, cap: 4)
	assert reader.peek(4)! == 'abc'.bytes()
}

// ChunkReader serves its input in small fixed chunks, forcing the
// BufferedReader to refill mid-line.
struct ChunkReader {
mut:
	chunks [][]u8
}

fn (mut c ChunkReader) read(mut buf []u8) !int {
	if c.chunks.len == 0 {
		return Eof{}
	}
	chunk := c.chunks[0]
	c.chunks.delete(0)
	return copy_bytes(mut buf, chunk)
}

fn collect_lines(mut it LineIterator) []string {
	mut got := []string{cap: 4}
	for {
		got << it.next() or { break }
	}
	return got
}

fn test_lines_iterator_across_buffer_refills() {
	mut cr := ChunkReader{
		chunks: ['ab\nc'.bytes(), 'd\nef'.bytes(), '\ngh\n'.bytes()]
	}
	mut br := new_buffered_reader(reader: cr, cap: 8)
	defer {
		br.free()
	}
	mut it := br.lines()
	assert collect_lines(mut it) == ['ab', 'cd', 'ef', 'gh']
}

fn test_lines_iterator_last_line_without_newline() {
	mut cr := ChunkReader{
		chunks: ['one\ntwo'.bytes()]
	}
	mut br := new_buffered_reader(reader: cr, cap: 8)
	defer {
		br.free()
	}
	mut it := br.lines()
	assert collect_lines(mut it) == ['one', 'two']
}

fn test_lines_iterator_crlf_and_empty_input() {
	mut cr := ChunkReader{
		chunks: ['a\r\nb\r\n'.bytes()]
	}
	mut br := new_buffered_reader(reader: cr, cap: 8)
	defer {
		br.free()
	}
	mut it := br.lines()
	assert collect_lines(mut it) == ['a', 'b']

	mut empty := ChunkReader{}
	mut bre := new_buffered_reader(reader: empty, cap: 8)
	defer {
		bre.free()
	}
	mut ite := bre.lines()
	assert collect_lines(mut ite) == []
}

fn test_byte_buffer_roundtrip() {
	mut b := new_byte_buffer(16)
	b.put_u8(0xAB)
	b.put_u16_be(0x1234)
	b.put_u16_le(0x5678)
	b.put_u32_be(0xDEADBEEF)
	b.put_u32_le(0xCAFEBABE)
	b.put_u64_be(0x0123456789ABCDEF)
	b.put_u64_le(0xFEDCBA9876543210)
	b.put_bytes('hi'.bytes())
	assert b.remaining() == 1 + 2 + 2 + 4 + 4 + 8 + 8 + 2
	b.flip()
	assert b.get_u8()! == 0xAB
	assert b.get_u16_be()! == 0x1234
	assert b.get_u16_le()! == 0x5678
	assert b.get_u32_be()! == 0xDEADBEEF
	assert b.get_u32_le()! == 0xCAFEBABE
	assert b.get_u64_be()! == 0x0123456789ABCDEF
	assert b.get_u64_le()! == 0xFEDCBA9876543210
	assert b.get_bytes(2)! == 'hi'.bytes()
	assert b.remaining() == 0
}

fn test_byte_buffer_compact_and_rewind() {
	mut b := new_byte_buffer(0)
	b.put_u32_be(1)
	b.put_u32_be(2)
	b.put_u32_be(3)
	b.flip()
	assert b.get_u32_be()! == 1
	b.compact()
	assert b.remaining() == 8, 'consumed bytes must be discarded'
	assert b.get_u32_be()! == 2
	b.rewind()
	assert b.remaining() == 8, 'rewind must restore the cursor'
	assert b.get_u32_be()! == 2
	assert b.get_u32_be()! == 3
	b.clear()
	assert b.remaining() == 0 && b.len() == 0
}

fn test_byte_buffer_underflow_does_not_consume() {
	mut b := new_byte_buffer(0)
	for width in [1, 2, 4, 8] {
		if _ := b.get_bytes(width) {
			assert false
		} else {
			assert err.msg() == 'io: ByteBuffer underflow'
		}
		assert b.remaining() == 0
	}
	if _ := b.get_u8() {
		assert false
	}
	if _ := b.get_u16_be() {
		assert false
	}
	if _ := b.get_u16_le() {
		assert false
	}
	if _ := b.get_u32_be() {
		assert false
	}
	if _ := b.get_u32_le() {
		assert false
	}
	if _ := b.get_u64_be() {
		assert false
	}
	if _ := b.get_u64_le() {
		assert false
	}
	b.put_bytes([u8(1), 2, 3])
	assert b.get_u8()! == 1
	for n in [-1, 2147483647, 3] {
		if _ := b.get_bytes(n) {
			assert false, 'must reject ${n}'
		} else {
			assert err.msg() == 'io: ByteBuffer underflow'
		}
		assert b.remaining() == 2
	}
	assert b.get_bytes(0)!.len == 0
	assert b.get_bytes(2)! == [u8(2), 3]
	b.clear()
	assert b.len() == 0
	assert b.remaining() == 0
}
