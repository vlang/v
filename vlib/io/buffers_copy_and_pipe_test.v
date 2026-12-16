module io

import time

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

struct ReadBuf {
mut:
	data []u8
	pos  int
}

fn (mut r ReadBuf) read(mut buf []u8) !int {
	if r.pos >= r.data.len {
		return Eof{}
	}
	n := copy_bytes(mut buf, r.data[r.pos..])
	r.pos += n
	return n
}

struct WriteBuf {
mut:
	data []u8
}

fn (mut w WriteBuf) write(buf []u8) !int {
	if buf.len == 0 {
		return error('empty buffer')
	}
	w.data << buf
	return buf.len
}

fn test_make_readerwriter_reads_what_the_reader_returns() {
	mut reader := ReadBuf{
		data: 'hello world'.bytes()
	}
	mut rw := make_readerwriter(&reader, &WriteBuf{})
	mut buf := []u8{len: 5}
	n := rw.read(mut buf) or { panic(err) }
	assert n == 5
	assert buf[0] == `h`
	assert buf[4] == `o`
	assert reader.pos == 5
}

fn test_make_readerwriter_writes_what_the_writer_accepts() {
	mut writer := &WriteBuf{ data: []u8{cap: 6} }
	mut rw := make_readerwriter(ReadBuf{}, writer)
	data := 'abcdef'.bytes()
	n := rw.write(data) or { panic(err) }
	assert n == 6
	assert writer.data == data
}

fn test_make_readerwriter_propagates_the_readers_eof() {
	mut rw := make_readerwriter(ReadBuf{}, &WriteBuf{})
	mut buf := []u8{len: 4}
	mut saw_eof := false
	rw.read(mut buf) or {
		assert err is Eof
		saw_eof = true
	}
	assert saw_eof, 'expected the reader to report eof'
}

fn test_make_readerwriter_propagates_the_writers_error() {
	mut writer := &WriteBuf{}
	mut rw := make_readerwriter(ReadBuf{}, writer)
	mut saw_error := false
	rw.write([]u8{}) or {
		assert err.msg() == 'empty buffer'
		saw_error = true
	}
	assert saw_error, 'expected the writer to reject an empty buffer'
	assert writer.data == []u8{}
}

// A readerwriter can copy bytes between its two halves, which is what `io.cp`
// uses it for.
fn test_make_readerwriter_copies_through_both_halves() {
	mut reader := ReadBuf{
		data: 'abcdefghij'.bytes()
	}
	mut writer := &WriteBuf{ data: []u8{cap: 8} }
	mut rw := make_readerwriter(&reader, writer)
	mut buf := []u8{len: 4}
	for _ in 0 .. 2 {
		read := rw.read(mut buf) or { panic(err) }
		written := rw.write(buf[..read]) or { panic(err) }
		assert written == read
	}
	assert writer.data == reader.data[..8]
	assert reader.pos == 8
}

fn copy_fixture_bytes(text string) []u8 {
	// The reader and assertions only read these static strings.
	return unsafe { text.str.vbytes(text.len) }
}

struct MemReader {
mut:
	data     []u8
	pos      int
	max_read int
	reads    int
}

fn (mut r MemReader) read(mut buf []u8) !int {
	r.reads++
	if r.pos >= r.data.len {
		return Eof{}
	}
	mut n := if buf.len < r.data.len - r.pos { buf.len } else { r.data.len - r.pos }
	if r.max_read > 0 && n > r.max_read {
		n = r.max_read
	}
	for i in 0 .. n {
		buf[i] = r.data[r.pos + i]
	}
	r.pos += n
	return n
}

struct MemWriter {
mut:
	data      []u8
	max_write int
	writes    int
}

fn (mut w MemWriter) write(buf []u8) !int {
	w.writes++
	n := if w.max_write > 0 && buf.len > w.max_write { w.max_write } else { buf.len }
	w.data << buf[..n]
	return n
}

fn test_copy() {
	mut src := MemReader{ data: copy_fixture_bytes('hello world') }
	mut dst := MemWriter{}
	n := copy(mut dst, mut src)!
	assert n == 11
	assert dst.data == copy_fixture_bytes('hello world')
}

fn test_copy_n() {
	mut src := MemReader{ data: copy_fixture_bytes('hello world') }
	mut dst := MemWriter{}
	n := copy_n(mut dst, mut src, 5)!
	assert n == 5
	assert dst.data == copy_fixture_bytes('hello')
}

fn test_copy_n_unexpected_eof() {
	mut src := MemReader{ data: copy_fixture_bytes('hi') }
	mut dst := MemWriter{}
	if _ := copy_n(mut dst, mut src, 5) {
		assert false
	} else {
		assert err.msg().contains('unexpected EOF')
	}
}

fn test_copy_buffer() {
	mut src := MemReader{ data: copy_fixture_bytes('abc') }
	mut dst := MemWriter{}
	n := copy_buffer(mut dst, mut src, mut []u8{len: 2})!
	assert n == 3
	assert dst.data == copy_fixture_bytes('abc')
}

// Exercise the default, bounded and caller-buffered entry points with the same
// reader/writer behavior. The bounded variant copies four bytes.
fn run_copy_variant(variant int, mut dst Writer, mut src Reader) !i64 {
	if variant == 0 {
		return copy(mut dst, mut src)
	}
	if variant == 1 {
		return copy_n(mut dst, mut src, 4)
	}
	mut buf := []u8{len: 2}
	return copy_buffer(mut dst, mut src, mut buf)
}

fn test_copy_short_reads_and_writes() {
	for variant in 0 .. 3 {
		mut src := MemReader{ data: copy_fixture_bytes('abcdef'), max_read: 3 }
		mut dst := MemWriter{ max_write: 2 }
		n := run_copy_variant(variant, mut dst, mut src)!
		expected := if variant == 1 { 'abcd' } else { 'abcdef' }
		assert n == expected.len
		assert dst.data == copy_fixture_bytes(expected)
		assert src.pos == expected.len
		assert dst.writes > 1
	}
}

fn test_copy_n_multiple_buffers_and_source_remainder() {
	data := []u8{len: 32 * 1024 + 5, init: u8(index % 251)}
	n := data.len - 2
	mut src := MemReader{ data: data }
	mut dst := MemWriter{
		data:      []u8{cap: n}
		max_write: 11
	}
	assert copy_n(mut dst, mut src, n)! == n
	assert dst.data == data[..n]
	assert src.pos == n
	mut rest := []u8{len: 2}
	assert src.read(mut rest)! == 2
	assert rest == data[n..]
}

fn test_copy_n_nonpositive_is_noop() {
	for n in [i64(0), -1]! {
		mut src := MemReader{ data: copy_fixture_bytes('abc') }
		mut dst := MemWriter{}
		assert copy_n(mut dst, mut src, n)! == 0
		assert src.reads == 0
		assert dst.writes == 0
	}
}

fn test_copy_empty_source() {
	mut src := MemReader{}
	mut dst := MemWriter{}
	assert copy(mut dst, mut src)! == 0
	assert dst.writes == 0
	mut buf := []u8{len: 3}
	assert copy_buffer(mut dst, mut src, mut buf)! == 0
	assert dst.writes == 0
}

fn test_copy_buffer_default_and_reuse() {
	mut src := MemReader{ data: copy_fixture_bytes('abc') }
	mut dst := MemWriter{}
	mut buf := []u8{}
	assert copy_buffer(mut dst, mut src, mut buf)! == 3
	assert buf.len == 32 * 1024
	assert dst.data == copy_fixture_bytes('abc')
	mut short_src := MemReader{ data: copy_fixture_bytes('abcdef') }
	mut short_dst := MemWriter{}
	mut short_buf := []u8{len: 2}
	assert copy_buffer(mut short_dst, mut short_src, mut short_buf)! == 6
	assert short_buf.len == 2
	assert short_dst.data == copy_fixture_bytes('abcdef')
}

struct CopyCountReader {
	count int
mut:
	calls int
}

fn (mut r CopyCountReader) read(mut _buf []u8) !int {
	r.calls++
	if r.calls > 1 {
		return Eof{}
	}
	return r.count
}

fn test_copy_rejects_invalid_read_counts() {
	for variant in 0 .. 3 {
		for count in [-1, 32 * 1024 + 1] {
			mut src := CopyCountReader{ count: count }
			mut dst := MemWriter{}
			if _ := run_copy_variant(variant, mut dst, mut src) {
				assert false, 'invalid read count must fail'
			} else {
				assert err.msg() == 'io: invalid read count'
			}
			assert src.calls == 1
			assert dst.writes == 0
		}
	}
}

fn test_copy_n_rejects_reads_beyond_remaining_limit() {
	mut src := CopyCountReader{ count: 3 }
	mut dst := MemWriter{}
	if _ := copy_n(mut dst, mut src, 2) {
		assert false, 'copy_n must reject a count beyond its bounded read buffer'
	} else {
		assert err.msg() == 'io: invalid read count'
	}
	assert dst.writes == 0
}

fn test_copy_zero_read_is_not_eof() {
	for variant in 0 .. 3 {
		mut src := CopyCountReader{}
		mut dst := MemWriter{}
		if _ := run_copy_variant(variant, mut dst, mut src) {
			assert false, 'a zero-byte read must not report a completed stream'
		} else {
			assert err.msg().contains('no progress')
			assert err !is Eof
		}
		assert src.calls == 1
		assert dst.writes == 0
	}
}

struct CopyCountWriter {
	count int
}

fn (mut w CopyCountWriter) write(_buf []u8) !int {
	return w.count
}

fn test_copy_rejects_invalid_write_counts() {
	for variant in 0 .. 3 {
		for count in [-1, 0, 5]! {
			mut src := MemReader{ data: copy_fixture_bytes('abcd') }
			mut dst := CopyCountWriter{ count: count }
			if _ := run_copy_variant(variant, mut dst, mut src) {
				assert false, 'invalid write count must fail'
			} else {
				assert err.msg().contains('write')
			}
		}
	}
}

struct CopyErrorReader {
	immediate bool
mut:
	calls int
}

fn (mut r CopyErrorReader) read(mut buf []u8) !int {
	r.calls++
	if !r.immediate && r.calls == 1 {
		buf[0] = `a`
		buf[1] = `b`
		return 2
	}
	return error_with_code('copy reader failure', 91)
}

fn test_copy_preserves_reader_errors() {
	for variant in 0 .. 3 {
		for immediate in [true, false] {
			mut src := CopyErrorReader{ immediate: immediate }
			mut dst := MemWriter{}
			if _ := run_copy_variant(variant, mut dst, mut src) {
				assert false, 'reader error must propagate'
			} else {
				assert err.msg() == 'copy reader failure'
				assert err.code() == 91
			}
			assert dst.data.bytestr() == if immediate { '' } else { 'ab' }
		}
	}
}

fn test_cp_preserves_reader_error() {
	mut src := CopyErrorReader{}
	mut dst := MemWriter{}
	cp(mut src, mut dst) or {
		assert err.code() == 91
		assert dst.data.bytestr() == 'ab'
		return
	}
	assert false, 'reader error must propagate'
}

fn test_read_all_preserves_reader_error() {
	if _ := read_all(reader: CopyErrorReader{}) {
		assert false, 'reader error must propagate'
	} else {
		assert err.code() == 91
	}
}

fn test_read_any_preserves_reader_error() {
	mut src := CopyErrorReader{}
	if _ := read_any(mut src) {
		assert false, 'reader error must propagate'
	} else {
		assert err.code() == 91
	}
}

struct CopyErrorWriter {
mut:
	data []u8
}

fn (mut w CopyErrorWriter) write(buf []u8) !int {
	if w.data.len == 0 {
		w.data << buf[0]
		return 1
	}
	return error_with_code('copy writer failure', 92)
}

fn test_copy_preserves_writer_errors_after_partial_write() {
	for variant in 0 .. 3 {
		mut src := MemReader{ data: copy_fixture_bytes('abcdef') }
		mut dst := CopyErrorWriter{}
		if _ := run_copy_variant(variant, mut dst, mut src) {
			assert false, 'writer error must propagate'
		} else {
			assert err.msg() == 'copy writer failure'
			assert err.code() == 92
		}
		assert dst.data == copy_fixture_bytes('a')
	}
}

struct CopyEofWriter {}

fn (mut w CopyEofWriter) write(_buf []u8) !int {
	return Eof{}
}

fn test_copy_writer_eof_is_an_error() {
	for variant in 0 .. 3 {
		mut src := MemReader{ data: copy_fixture_bytes('abcdef') }
		mut dst := CopyEofWriter{}
		if _ := run_copy_variant(variant, mut dst, mut src) {
			assert false, 'only reader Eof can complete a copy'
		} else {
			assert err is Eof
		}
	}
}

fn copy_bytes_fixture(text string) []u8 {
	// Only static strings are borrowed as read-only sources or expected values.
	return unsafe { text.str.vbytes(text.len) }
}

fn test_copy_bytes_uses_lengths_and_preserves_destination() {
	mut dst := 'xxxxx'.bytes()
	assert copy_bytes(mut dst, copy_bytes_fixture('abc')) == 3
	assert dst == copy_bytes_fixture('abcxx')
	assert copy_bytes(mut dst, copy_bytes_fixture('123456')) == 5
	assert dst == copy_bytes_fixture('12345')
	assert dst.len == 5
	mut empty := []u8{cap: 8}
	assert copy_bytes(mut empty, copy_bytes_fixture('abc')) == 0
	assert empty.len == 0
	assert copy_bytes(mut dst, []u8{}) == 0
	assert dst == copy_bytes_fixture('12345')
}

fn test_copy_bytes_overlapping_slices() {
	mut forward := 'abcdef'.bytes()
	assert copy_bytes(mut forward[2..], forward[..4]) == 4
	assert forward == copy_bytes_fixture('ababcd')
	mut backward := 'abcdef'.bytes()
	assert copy_bytes(mut backward[..4], backward[2..]) == 4
	assert backward == copy_bytes_fixture('cdefef')
	assert copy_bytes(mut backward, backward) == 6
	assert backward == copy_bytes_fixture('cdefef')
}

fn test_copy_bytes_function_value() {
	copier := copy_bytes
	mut dst := []u8{len: 3}
	assert copier(mut dst, copy_bytes_fixture('abcd')) == 3
	assert dst == copy_bytes_fixture('abc')
}

fn test_pipe_roundtrip() {
	r, w := pipe()
	spawn fn (w &PipeWriter) {
		w.write('hello'.bytes()) or {}
		w.close()
	}(w)
	data := read_all(ReadAllConfig{ reader: r, read_to_end_of_stream: true }) or { panic(err) }
	assert data.bytestr() == 'hello'
	r.close()
}

fn test_pipe_write_after_reader_close() {
	r, w := pipe()
	r.close()
	if _ := w.write('x'.bytes()) {
		assert false
	} else {
		assert true
	}
}

fn test_pipe_close_with_error() {
	r, w := pipe()
	spawn fn (w &PipeWriter) {
		w.close_with_error(error('boom'))
	}(w)
	mut buf := []u8{len: 10}
	if _ := r.read(mut buf) {
		assert false
	} else {
		assert err.msg() == 'boom'
	}
}

struct PipeWriteResult {
	count   int
	message string
}

fn pipe_test_write(w &PipeWriter, data []u8, started chan bool, done chan PipeWriteResult) {
	started <- true
	n := w.write(data) or {
		done <- PipeWriteResult{ message: err.msg() }
		return
	}
	done <- PipeWriteResult{ count: n }
}

fn pipe_test_wait_write(done chan PipeWriteResult) PipeWriteResult {
	select {
		result := <-done {
			return result
		}
		5 * time.second {
			panic('pipe writer did not finish')
		}
	}
	return PipeWriteResult{}
}

fn pipe_test_expect_waiting(done chan PipeWriteResult) {
	select {
		result := <-done {
			assert false, 'write returned before its bytes were read: ${result}'
		}
		20 * time.millisecond {
		}
	}
}

fn test_pipe_write_waits_for_every_byte() {
	r, w := pipe()
	defer { r.close() }
	started := chan bool{cap: 1}
	done := chan PipeWriteResult{cap: 1}
	spawn pipe_test_write(w, 'abcdef'.bytes(), started, done)
	_ = <-started
	pipe_test_expect_waiting(done)
	mut prefix := []u8{len: 2}
	assert r.read(mut prefix)! == 2
	assert prefix.bytestr() == 'ab'
	pipe_test_expect_waiting(done)
	mut suffix := []u8{len: 8}
	assert r.read(mut suffix)! == 4
	assert suffix[..4].bytestr() == 'cdef'
	assert pipe_test_wait_write(done) == PipeWriteResult{ count: 6 }
}

fn test_pipe_reader_first_close_error_reaches_writers() {
	r, w := pipe()
	r.close_with_error(error('first reader error'))
	r.close_with_error(error('second reader error'))
	r.close()
	if _ := w.write('x'.bytes()) {
		assert false
	} else {
		assert err.msg() == 'first reader error'
	}
}

fn test_pipe_writer_first_close_error_reaches_readers() {
	r, w := pipe()
	w.close_with_error(error('first writer error'))
	w.close_with_error(error('second writer error'))
	w.close()
	mut buf := []u8{len: 1}
	if _ := r.read(mut buf) {
		assert false
	} else {
		assert err.msg() == 'first writer error'
	}
}

fn test_pipe_writer_close_preserves_eof() {
	r, w := pipe()
	w.close()
	w.close_with_error(error('later'))
	mut buf := []u8{len: 1}
	if _ := r.read(mut buf) {
		assert false
	} else {
		assert err is Eof
	}
}

fn test_pipe_reader_close_releases_active_and_queued_writers() {
	r, w := pipe()
	started := chan bool{cap: 2}
	done := chan PipeWriteResult{cap: 2}
	spawn pipe_test_write(w, 'abcd'.bytes(), started, done)
	_ = <-started
	mut prefix := []u8{len: 1}
	assert r.read(mut prefix)! == 1
	assert prefix[0] == `a`
	spawn pipe_test_write(w, 'ef'.bytes(), started, done)
	_ = <-started
	r.close_with_error(error('reader stopped'))
	for _ in 0 .. 2 {
		assert pipe_test_wait_write(done).message == 'reader stopped'
	}
	if _ := r.read(mut prefix) {
		assert false, 'closed reader returned buffered data'
	} else {
		assert err.msg() == 'io: pipe closed'
	}
}

fn test_pipe_writer_close_releases_partial_write() {
	r, w := pipe()
	started := chan bool{cap: 1}
	done := chan PipeWriteResult{cap: 1}
	spawn pipe_test_write(w, 'abcd'.bytes(), started, done)
	_ = <-started
	mut prefix := []u8{len: 1}
	assert r.read(mut prefix)! == 1
	w.close_with_error(error('writer stopped'))
	assert pipe_test_wait_write(done).message == 'io: pipe closed'
	if _ := r.read(mut prefix) {
		assert false
	} else {
		assert err.msg() == 'writer stopped'
	}
}

fn pipe_test_read_until_close(r &PipeReader, started chan bool, done chan string) {
	started <- true
	mut buf := []u8{len: 1}
	if _ := r.read(mut buf) {
		done <- 'unexpected data'
	} else {
		done <- err.msg()
	}
}

fn test_pipe_close_wakes_all_readers() {
	for close_reader in [false, true] {
		r, w := pipe()
		started := chan bool{cap: 2}
		done := chan string{cap: 2}
		for _ in 0 .. 2 {
			spawn pipe_test_read_until_close(r, started, done)
		}
		for _ in 0 .. 2 {
			_ = <-started
		}
		if close_reader {
			r.close()
		} else {
			w.close_with_error(error('writer stopped'))
		}
		for _ in 0 .. 2 {
			select {
				message := <-done {
					assert message == if close_reader {
						'io: pipe closed'
					} else {
						'writer stopped'
					}
				}
				5 * time.second {
					panic('pipe reader did not finish')
				}
			}
		}
	}
}

fn test_pipe_parallel_writes_do_not_interleave() {
	r, w := pipe()
	defer { r.close() }
	started := chan bool{cap: 2}
	done := chan PipeWriteResult{cap: 2}
	spawn pipe_test_write(w, 'ABCD'.bytes(), started, done)
	spawn pipe_test_write(w, 'wxyz'.bytes(), started, done)
	mut all := []u8{}
	mut byte := []u8{len: 1}
	for _ in 0 .. 8 {
		assert r.read(mut byte)! == 1
		all << byte[0]
	}
	assert all.bytestr() in ['ABCDwxyz', 'wxyzABCD']
	for _ in 0 .. 2 {
		assert pipe_test_wait_write(done) == PipeWriteResult{ count: 4 }
	}
}

fn test_pipe_empty_operations_are_noops() {
	r, w := pipe()
	mut empty := []u8{}
	assert r.read(mut empty)! == 0
	assert w.write(empty)! == 0
	r.close()
	w.close()
	assert r.read(mut empty)! == 0
	assert w.write(empty)! == 0
}
