module io

import os
import rand

struct Buf {
pub:
	bytes []u8
mut:
	i int
}

fn (mut b Buf) read(mut buf []u8) !int {
	if !(b.i < b.bytes.len) {
		return Eof{}
	}
	n := copy_bytes(mut buf, b.bytes[b.i..])
	b.i += n
	return n
}

fn test_read_all() {
	data := '123123123123123123123123123123'.bytes()
	res := read_all(reader: Buf{ bytes: data }) or {
		assert false
		''.bytes()
	}
	assert res == data
}

fn test_read_all_huge() {
	text := '123'.repeat(1_000)
	block := text.bytes()
	data := block.repeat(100)
	// The conversions allocate separate buffers, and only data is read below.
	unsafe {
		text.free()
		block.free()
	}
	defer {
		// Keep the input alive for the read and byte comparison.
		unsafe { data.free() }
	}
	res := read_all(reader: Buf{ bytes: data }) or {
		assert false
		''.bytes()
	}
	assert res == data
}

struct ZeroReadAfterDataReader {
mut:
	call_count int
}

fn (mut r ZeroReadAfterDataReader) read(mut buf []u8) !int {
	match r.call_count {
		0 {
			r.call_count++
			return copy_bytes(mut buf, 'hello'.bytes())
		}
		1 {
			r.call_count++
			return 0
		}
		else {
			return error('unexpected extra read after zero-length read')
		}
	}
}

fn test_read_all_stops_on_zero_length_read_after_partial_data() {
	mut reader := &ZeroReadAfterDataReader{}
	res := read_all(reader: reader) or {
		assert false
		''.bytes()
	}
	assert res == 'hello'.bytes()
	assert reader.call_count == 2
}

struct ZeroThenDataReader {
mut:
	source      Buf
	empty_reads int
}

fn (mut s ZeroThenDataReader) read(mut buf []u8) !int {
	if buf.len == 0 {
		return 0
	}
	if s.empty_reads == 0 {
		s.empty_reads++
		return 0
	}
	return s.source.read(mut buf)
}

fn test_stringreadertest() {
	check_all_lines('12345\n')
}

fn test_stringreadertest2() {
	check_all_lines('12345\r\n')
}

fn check_all_lines(line string) {
	lines_per_block := 1_000
	block_count := 100
	block := line.repeat(lines_per_block).bytes()
	data := block.repeat(block_count)
	// Repeating the block creates an independent buffer.
	unsafe { block.free() }
	mut r := new_buffered_reader(reader: Buf{ bytes: data })
	defer {
		r.free()
		// The test owns the input borrowed by the reader.
		unsafe { data.free() }
	}
	for i := 0; true; i++ {
		if read := r.read_line() {
			// The line count is all this test needs from the returned string.
			unsafe { read.free() }
		} else {
			assert i == lines_per_block * block_count
			break
		}
	}
	if _ := r.read_line() {
		assert false
	}
	leftover := read_all(reader: r) or {
		assert false
		panic('bad')
	}
	if leftover.len > 0 {
		assert false
	}
}

fn test_leftover() {
	text := 'This is a test\r\nNice try!'
	mut r := new_buffered_reader(reader: Buf{ bytes: text.bytes() }, cap: 32)
	_ := r.read_line() or {
		assert false
		panic('bad')
	}
	line2 := r.read_line() or {
		assert false
		panic('bad')
	}
	assert line2 == 'Nice try!'
	if _ := r.read_line() {
		assert false
		panic('bad')
	}
	assert r.end_of_stream()
}

fn test_read_line_strips_crlf_across_buffer_fills() {
	text := '12345\r\n67890\r\n'
	mut r := new_buffered_reader(reader: Buf{ bytes: text.bytes() }, cap: 2)
	assert r.read_line()! == '12345'
	assert r.read_line()! == '67890'
	if _ := r.read_line() {
		assert false
	}
	assert r.end_of_stream()
}

fn test_totalread_read() {
	text := 'Some testing text'
	mut r := new_buffered_reader(reader: Buf{ bytes: text.bytes() }, cap: 32)

	mut buf := []u8{len: text.len}
	total := r.read(mut buf) or {
		assert false
		panic('bad')
	}

	assert r.total_read == total
}

fn test_buffered_reader_retries_zero_length_reads() {
	data := 'Some testing text'.bytes()
	s := ZeroThenDataReader{
		source: Buf{ bytes: data }
	}
	mut r := new_buffered_reader(reader: s, cap: 32, retries: 2)
	mut buf := []u8{len: data.len}
	total := r.read(mut buf) or {
		assert false
		panic('bad')
	}

	assert total == data.len
	assert buf[..total] == data
	assert r.total_read == total
}

struct NegativeReader {
mut:
	read_count int
}

fn (mut r NegativeReader) read(mut _ []u8) !int {
	r.read_count++
	return -1
}

fn test_read_all_errors_on_negative_read_count() {
	mut reader := &NegativeReader{}
	if _ := read_all(reader: reader) {
		assert false
	} else {
		assert err.msg() == 'io.read_all: reader returned a negative read count (-1)'
	}
	assert reader.read_count == 1
}

fn test_read_any_errors_on_negative_read_count() {
	mut reader := &NegativeReader{}
	if _ := read_any(mut reader) {
		assert false
	} else {
		assert err.msg() == 'io.read_any: reader returned a negative read count (-1)'
	}
	assert reader.read_count == 1
}

fn test_totalread_readline() {
	text := 'Some testing text\nmore_enters'
	mut r := new_buffered_reader(reader: Buf{ bytes: text.bytes() }, cap: 32)

	_ := r.read_line() or {
		assert false
		panic('bad')
	}
	_ := r.read_line() or {
		assert false
		panic('bad')
	}

	assert r.total_read == text.len
}

fn test_read_line_until_zero_terminated() {
	text := 'This is a test\0Nice try!\0'
	mut r := new_buffered_reader(reader: Buf{ bytes: text.bytes() }, cap: 32)
	line1 := r.read_line(delim: `\0`) or {
		assert false
		panic('bad')
	}
	assert line1 == 'This is a test'
	line2 := r.read_line(delim: `\0`) or {
		assert false
		panic('bad')
	}
	assert line2 == 'Nice try!'
	if _ := r.read_line(delim: `\0`) {
		assert false
		panic('bad')
	}
	assert r.end_of_stream()
}

// ShortReader returns at most 2 bytes per read call, exercising the
// short-read looping of read_exact.
struct ShortReader {
	data string
mut:
	pos int
}

fn (mut r ShortReader) read(mut buf []u8) !int {
	if r.pos == r.data.len {
		return Eof{}
	}
	want := if buf.len < 2 { buf.len } else { 2 }
	remaining := r.data.len - r.pos
	n := if remaining < want { remaining } else { want }
	for i in 0 .. n {
		buf[i] = r.data[r.pos + i]
	}
	r.pos += n
	return n
}

fn test_read_exact_fills_across_short_reads() {
	mut r := ShortReader{
		data: 'hello world'
	}
	mut buf := []u8{len: 11}
	read_exact(mut r, mut buf)!
	assert buf.bytestr() == 'hello world'
}

fn test_read_exact_errors_on_short_stream() {
	mut r := ShortReader{
		data: 'hi'
	}
	mut buf := []u8{len: 5}
	read_exact(mut r, mut buf) or {
		assert err is Eof, 'short stream must surface Eof'
		return
	}
	assert false, 'read_exact must error on a short stream'
}

fn test_read_exact_empty_buffer_succeeds() {
	mut r := ShortReader{
		data: 'hi'
	}
	mut buf := []u8{len: 0}
	read_exact(mut r, mut buf)!
	assert r.pos == 0, 'empty read must not consume input'
}

struct ExactCountReader {
	counts []int
mut:
	pos int
}

fn (mut r ExactCountReader) read(mut _ []u8) !int {
	n := r.counts[r.pos]
	r.pos++
	return n
}

fn test_read_exact_rejects_oversized_later_read() {
	mut r := ExactCountReader{
		counts: [1, 3]
	}
	mut buf := []u8{len: 3}
	read_exact(mut r, mut buf) or {
		assert err.msg() == 'io.read_exact: reader returned a read count larger than the buffer (3)'
		return
	}
	assert false, 'oversized read must not be accepted as a filled buffer'
}

fn test_read_exact_rejects_negative_read() {
	mut r := ExactCountReader{
		counts: [-1]
	}
	mut buf := []u8{len: 3}
	read_exact(mut r, mut buf) or {
		assert err.msg() == 'io.read_exact: reader returned a negative read count (-1)'
		return
	}
	assert false, 'negative read must be rejected'
}

fn test_read_exact_zero_read_is_eof() {
	mut r := ExactCountReader{
		counts: [0]
	}
	mut buf := []u8{len: 3}
	read_exact(mut r, mut buf) or {
		assert err is Eof
		return
	}
	assert false, 'zero read must return Eof'
}

struct TestBytesReader {
	data string
mut:
	pos int
}

fn (mut r TestBytesReader) read(mut buf []u8) !int {
	if r.pos >= r.data.len {
		return 0
	}
	n := if buf.len < r.data.len - r.pos { buf.len } else { r.data.len - r.pos }
	for i in 0 .. n {
		buf[i] = r.data[r.pos + i]
	}
	r.pos += n
	return n
}

fn test_read_at_least_ok() {
	mut r := TestBytesReader{ data: 'hello world' }
	mut buf := []u8{len: 5}
	n := read_at_least(mut r, mut buf, 3)!
	assert n >= 3
	assert buf.bytestr() == 'hello'
}

fn test_read_at_least_eof() {
	mut r := TestBytesReader{ data: 'hi' }
	mut buf := []u8{len: 5}
	if _ := read_at_least(mut r, mut buf, 3) {
		assert false
	} else {
		assert err.msg().contains('EOF') || err.msg().contains('unexpected')
	}
}

// ChunkReader stops at split_at when a test needs a short read before EOF.
struct ChunkReader {
	data     string
	split_at int
mut:
	offset int
}

fn (mut c ChunkReader) read(mut buf []u8) !int {
	if c.offset == c.data.len {
		return Eof{}
	}
	end := if c.offset < c.split_at { c.split_at } else { c.data.len }
	remaining := end - c.offset
	n := if buf.len < remaining { buf.len } else { remaining }
	for i in 0 .. n {
		buf[i] = c.data[c.offset + i]
	}
	c.offset += n
	return n
}

fn drain(mut r Reader) []u8 {
	mut b := []u8{len: 64}
	mut n := 0
	for {
		got := r.read(mut b[n..]) or { break }
		if got == 0 {
			break
		}
		n += got
		if n == b.len {
			unsafe { b.grow_len(64) }
		}
	}
	return b[..n]
}

fn test_limited_reader() {
	mut cr := ChunkReader{
		data: 'abcdefghij'
	}
	mut l := limited_reader(cr, 4)
	assert drain(mut l) == 'abcd'.bytes()
	// exhausted: further reads report Eof
	mut b := []u8{len: 4}
	l.read(mut b) or {
		assert err is Eof
		return
	}
	assert false, 'exhausted limited reader must report Eof'
}

fn test_tee_reader_mirrors() {
	path := os.join_path(os.temp_dir(), 'v_io_tee_test.txt')
	mut w := os.open_file(path, 'w') or { panic('must open: ${err}') }
	defer {
		w.close()
		os.rm(path) or {}
	}
	cr := &ChunkReader{
		data: 'hi'
	}
	tr := tee_reader(cr, w)
	assert drain(mut Reader(tr)) == 'hi'.bytes()
	w.close()
	assert os.read_file(path) or { panic('must read: ${err}') } == 'hi'
}

fn test_multi_reader_concatenates() {
	mut c1 := &ChunkReader{
		data: 'ab'
	}
	mut c2 := &ChunkReader{
		data: 'cd'
	}
	mut m := multi_reader([Reader(c1), Reader(c2)])
	assert drain(mut Reader(m)) == 'abcd'.bytes()
	mut empty := multi_reader([]Reader{})
	mut eb := []u8{len: 4}
	empty.read(mut eb) or {
		assert err is Eof
		return
	}
	assert false, 'empty multi_reader must report Eof'
}

fn test_section_reader_window() {
	mut cr := ChunkReader{
		data: 'abcdefghij'
	}
	mut s := section_reader(cr, 5)
	assert drain(mut Reader(s)) == 'abcde'.bytes()
	mut b := []u8{len: 4}
	s.read(mut b) or {
		assert err is Eof
		return
	}
	assert false, 'section reader must stop at the window end'
}

fn test_read_byte_and_full() {
	mut c := ChunkReader{
		data:     'xyz'
		split_at: 1
	}
	assert read_byte(mut Reader(c))! == `x`
	assert read_byte(mut Reader(c))! == `y`
	mut rest := []u8{len: 1}
	read_full(mut Reader(c), mut rest)!
	assert rest.bytestr() == 'z'
	if _ := read_byte(mut Reader(c)) {
		assert false, 'read_byte at Eof must error'
	} else {
		assert err is Eof
	}
	if _ := read_full(mut Reader(c), mut rest) {
		assert false, 'read_full past Eof must error'
	} else {
		assert err is Eof
	}
}

fn test_buffered_read_byte_and_unread() {
	mut cr := ChunkReader{
		data: 'hey'
	}
	mut br := new_buffered_reader(reader: cr, cap: 8)
	defer {
		br.free()
	}
	assert br.read_byte()! == `h`
	assert br.read_byte()! == `e`
	br.unread_byte()!
	assert br.read_byte()! == `e`
	assert br.read_byte()! == `y`
	if _ := br.read_byte() {
		assert false, 'buffered read_byte at Eof must error'
	} else {
		assert err is Eof
	}
	if _ := br.unread_byte() {
		assert false, 'unread after failed read must error'
	} else {
		assert err.msg().contains('no byte to unread')
	}
}

struct OpsCountReader {
	count int
}

fn (mut r OpsCountReader) read(mut _buf []u8) !int {
	return r.count
}

struct OpsShortWriter {}

fn (mut w OpsShortWriter) write(buf []u8) !int {
	return buf.len - 1
}

struct OpsRecoveringReader {
mut:
	step int
}

fn (mut r OpsRecoveringReader) read(mut buf []u8) !int {
	r.step++
	if r.step == 1 { return error('recoverable reader failure') }
	if r.step == 2 { return 0 }
	if r.step == 3 {
		buf[0] = `a`
		return 1
	}
	return Eof{}
}

fn test_reader_combinators_preserve_buffer_length() {
	mut limited := limited_reader(&ChunkReader{ data: 'abcd' }, 2)
	mut section := section_reader(&ChunkReader{ data: 'abcd' }, 2)
	mut buf := []u8{len: 8, init: `x`}
	assert limited.read(mut buf)! == 2
	assert buf.len == 8
	assert buf.bytestr() == 'abxxxxxx'
	assert section.read(mut buf)! == 2
	assert buf.len == 8
	assert buf.bytestr() == 'abxxxxxx'
}

fn test_multi_reader_propagates_errors_and_preserves_zero_reads() {
	mut multi := multi_reader([Reader(&OpsRecoveringReader{}), Reader(&ChunkReader{ data: 'b' })])
	mut buf := []u8{len: 4}
	if _ := multi.read(mut buf) {
		assert false, 'non-EOF reader errors must surface'
	} else {
		assert err.msg() == 'recoverable reader failure'
	}
	assert multi.read(mut buf)! == 0
	assert multi.read(mut buf)! == 1
	assert buf[0] == `a`
	assert multi.read(mut buf)! == 1
	assert buf[0] == `b`
}

fn test_tee_reader_rejects_short_writes() {
	mut tee := tee_reader(&ChunkReader{ data: 'abc' }, &OpsShortWriter{})
	mut buf := []u8{len: 4}
	if _ := tee.read(mut buf) {
		assert false, 'a short write must surface'
	} else {
		assert err.msg().contains('short or invalid write')
	}
}

fn test_reader_combinators_reject_invalid_counts() {
	for count in [-1, 5] {
		mut buf := []u8{len: 4}
		mut limited := limited_reader(&OpsCountReader{ count: count }, 2)
		mut section := section_reader(&OpsCountReader{ count: count }, 2)
		mut multi := multi_reader([Reader(&OpsCountReader{ count: count })])
		mut tee := tee_reader(&OpsCountReader{ count: count }, &OpsShortWriter{})
		mut readers := [Reader(limited), Reader(section), Reader(multi), Reader(tee)]
		for mut reader in readers {
			if _ := reader.read(mut buf) {
				assert false
			} else {
				assert err.msg() == 'io: invalid read count'
			}
		}
		mut reader := Reader(&OpsCountReader{ count: count })
		if _ := read_byte(mut reader) {
			assert false
		} else {
			assert err.msg() == 'io: invalid read count'
		}
		if _ := read_full(mut reader, mut buf) {
			assert false
		} else {
			assert err.msg() == 'io: invalid read count'
		}
	}
	mut zero := Reader(&OpsCountReader{})
	mut buf := []u8{len: 1}
	if _ := read_full(mut zero, mut buf) {
		assert false
	} else {
		assert err.msg() == 'io: read_full: no progress'
	}
}

fn test_buffered_unread_byte_tracks_last_operation() {
	mut br := new_buffered_reader(reader: &ChunkReader{ data: 'abcdef' }, cap: 8)
	defer { br.free() }
	assert br.read_byte()! == `a`
	assert br.total_read == 1
	br.unread_byte()!
	assert br.total_read == 0
	if _ := br.unread_byte() {
		assert false
	} else {
		assert err.msg().contains('no byte')
	}
	assert br.read_byte()! == `a`
	mut buf := []u8{len: 1}
	assert br.read(mut buf)! == 1
	if _ := br.unread_byte() {
		assert false
	} else {
		assert err.msg().contains('no byte')
	}
	assert br.read_byte()! == `c`
	assert br.peek(1)! == [u8(`d`)]
	if _ := br.unread_byte() {
		assert false
	} else {
		assert err.msg().contains('no byte')
	}
	assert br.read_byte()! == `d`
	assert br.read_line()! == 'ef'
	if _ := br.unread_byte() {
		assert false
	} else {
		assert err.msg().contains('no byte')
	}
}

// seek_to repositions any Seeker; used to prove os.File satisfies Seeker.
fn seek_to(mut s Seeker, pos i64) ! {
	s.seek(pos, .start)!
}

fn test_seeker_with_os_file() {
	root := os.join_path(os.vtmp_dir(), 'io_seeker_${os.getpid()}')
	// mkdir fails if the directory already exists, so this test only owns a new fixture.
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'input.txt')
	os.write_file(path, 'hello')!
	mut f := os.open(path)!
	defer {
		f.close()
	}
	// os.File passed as Seeker: conformance is checked by the compiler.
	seek_to(mut f, 1)!
	mut buf := []u8{len: 1}
	n := f.read(mut buf)!
	assert n == 1
	assert buf == [u8(`e`)]
}

struct StringReader {
	data []u8
mut:
	place int
}

fn (mut s StringReader) read(mut buf []u8) !int {
	$if debug {
		eprintln('>>>> StringReader.read output buf.len: ${buf.len}')
	}
	// An exhausted input returns zero bytes to exercise the buffered reader's retries.
	read := copy_bytes(mut buf, s.data[s.place..])
	s.place += read
	return read
}

fn read_one_byte_at_a_time(data []u8, capacity int, mut buf []u8, mut res []u8) {
	mut stream := new_buffered_reader(reader: StringReader{ data: data }, cap: capacity)

	mut i := 0
	for {
		z := stream.read(mut buf) or { break }
		res << buf[0]
		$if debug {
			println('capacity: ${capacity}, i: ${i}, buf: ${buf} | z: ${z}')
		}
		i++
	}
}

// test_reading_from_a_string checks byte-by-byte reads across a range of buffer capacities.
pub fn test_reading_from_a_string() {
	inputs := ['a', 'ab', 'abc', 'abcde', 'x'.repeat(1000)].map(it.bytes())
	mut buf := []u8{len: 1}
	mut res := []u8{cap: inputs.last().len}
	for capacity in 1 .. 1000 {
		for input in inputs {
			res.clear()
			read_one_byte_at_a_time(input, capacity, mut buf, mut res)
			assert res == input, 'capacity ${capacity}, input of ${input.len} bytes'
		}
	}
}

// test_buffered_reader_readline checks line splitting and end of input with a custom reader.
pub fn test_buffered_reader_readline() {
	text := 'hello\nworld'
	want := text.split_into_lines()
	mut stream := new_buffered_reader(reader: StringReader{ data: text.bytes() }, cap: 32)
	mut i := 0
	for {
		line := stream.read_line() or {
			assert err is Eof
			break
		}
		assert i < want.len
		assert want[i] == line
		i++
	}
}

fn small_amount() int {
	return int(rand.u8()) + 1
}

struct ArrayWriter {
pub mut:
	result []u8
}

// implement io.Writer
fn (mut aw ArrayWriter) write(buf []u8) !int {
	aw.result << buf
	return buf.len
}

struct ChunkedArrayWriter {
	chunk int
pub mut:
	result []u8
}

fn (mut cw ChunkedArrayWriter) write(buf []u8) !int {
	if buf.len == 0 {
		return 0
	}
	n := if buf.len < cw.chunk { buf.len } else { cw.chunk }
	cw.result << buf[..n]
	return n
}

struct FailOnceChunkedWriter {
	chunk int
pub mut:
	result []u8
mut:
	writes int
}

fn (mut fw FailOnceChunkedWriter) write(buf []u8) !int {
	if fw.writes == 1 {
		fw.writes++
		return error('forced write failure')
	}
	fw.writes++
	n := if buf.len < fw.chunk { buf.len } else { fw.chunk }
	fw.result << buf[..n]
	return n
}

struct ZeroProgressWriter {}

fn (mut w ZeroProgressWriter) write(buf []u8) !int {
	return 0
}

// write less than max bytes, returns number of bytes written
// data is written in chunks.
fn write_random_data(mut aw ArrayWriter, mut bw BufferedWriter, max int) !int {
	less_than_max := max - 255 // guarantee 1 full u8 less than max
	mut total := 0
	for total < less_than_max {
		r := rand.u8()
		d := rand.bytes(r)!
		w := bw.write(d)!
		total += w
	}
	return total
}

fn test_flush() {
	mut aw := ArrayWriter{}
	max := 65536
	mut bw := new_buffered_writer(writer: &aw, cap: max)!

	// write less data than buffer capacity, the underlying writer should receive no data.
	written := write_random_data(mut aw, mut bw, 65536)!
	assert written == bw.buffered()
	assert aw.result.len == 0

	bw.flush()!
	assert aw.result.len == written
	assert bw.buffered() == 0
	assert bw.available() == max
}

fn test_write() {
	mut aw := ArrayWriter{}
	max := 65536
	mut bw := new_buffered_writer(writer: &aw, cap: max)!

	// write less data than buffer capacity, the underlying writer should receive no data.
	written := write_random_data(mut aw, mut bw, 65536)!
	assert written == bw.buffered()

	// now exceed buffer capacity by a little
	little := small_amount()
	excess := bw.available() + little
	excess_data := rand.bytes(excess)!
	w := bw.write(excess_data)!
	assert w == excess
	assert bw.buffered() == little
	assert bw.available() == max - little
	assert aw.result.len == max
}

fn test_write_big() {
	mut aw := ArrayWriter{}
	max := 65536
	mut bw := new_buffered_writer(writer: &aw, cap: max)!

	more_than_max := max + small_amount()
	big_source := rand.bytes(more_than_max)!
	w := bw.write(big_source)!
	assert w == more_than_max
	assert bw.buffered() == 0
	assert bw.available() == max
	assert aw.result.len == more_than_max
}

// create_data returns an array with `n` elements plus `\n` as last character.
fn create_data(n int) []u8 {
	mut res := []u8{}
	for i := 0; i < n; i++ {
		res << `X`
	}
	res << `\n`
	return res
}

fn test_simple_write() {
	mut aw := ArrayWriter{}
	mut bw := new_buffered_writer(writer: &aw, cap: 10)!
	mut data := create_data(6)
	w1 := bw.write(data)!

	// add data to buffer, less than cap
	// data is written to buffer, not to underlying writer.
	assert w1 == 7 // 6*x + \n
	assert bw.buffered() == 7
	assert aw.result.len == 0

	// add more data, exceed cap
	// data is flushed to underlying writer when buffer is full, then more data is written to buffer.
	w2 := bw.write(data)!
	assert w2 == 7
	assert bw.buffered() == 4
	assert aw.result.len == 10

	// exceed cap immediately
	// all data is written without buffering
	aw.result = []u8{}
	data = create_data(33)
	bw.reset()
	w3 := bw.write(data)!
	assert w3 == data.len
	assert bw.buffered() == 0
	assert aw.result.len == 34 // 33*x + \n
}

fn test_simple_flush() {
	mut aw := ArrayWriter{}
	mut bw := new_buffered_writer(writer: &aw, cap: 10)!
	data := create_data(6)
	w := bw.write(data)!

	assert w == 7 // 6*x + \n
	assert bw.buffered() == 7

	bw.flush()!
	assert bw.buffered() == 0
	assert aw.result.len == 7
}

fn test_flush_handles_partial_writes() {
	mut cw := ChunkedArrayWriter{
		chunk: 2
	}
	mut bw := new_buffered_writer(writer: &cw, cap: 8)!
	data := 'abcdefg'.bytes()

	written := bw.write(data)!
	assert written == data.len
	assert bw.buffered() == data.len
	assert cw.result.len == 0

	bw.flush()!
	assert bw.buffered() == 0
	assert cw.result == data
}

fn test_flush_preserves_unwritten_data_on_error() {
	mut fw := FailOnceChunkedWriter{
		chunk: 3
	}
	mut bw := new_buffered_writer(writer: &fw, cap: 8)!
	data := 'abcdefg'.bytes()
	_ = bw.write(data)!

	if _ := bw.flush() {
		assert false
	} else {
		assert err.msg() == 'forced write failure'
	}
	assert fw.result == 'abc'.bytes()
	assert bw.buffered() == 4
	assert bw.buf[..bw.buffered()] == 'defg'.bytes()

	bw.flush()!
	assert bw.buffered() == 0
	assert fw.result == data
}

fn test_write_returns_error_for_zero_progress_writes() {
	mut zw := ZeroProgressWriter{}
	mut bw := new_buffered_writer(writer: &zw, cap: 4)!

	if _ := bw.write('12345'.bytes()) {
		assert false
	} else {
		assert err.msg() == 'writer returned an invalid number of bytes while writing'
	}
	assert bw.buffered() == 0
}

fn discard_input(text string) []u8 {
	// The discard writer only reads the length of these static strings.
	return unsafe { text.str.vbytes(text.len) }
}

fn test_discard() {
	mut d := Discard{}
	n := d.write(discard_input('hello'))!
	assert n == 5
}

fn test_discard_empty_and_repeated_writes() {
	mut d := discard
	assert d.write([]u8{})! == 0
	assert d.write(discard_input('first'))! == 5
	assert d.write([]u8{})! == 0
	assert d.write(discard_input('second'))! == 6
}

fn test_discard_implements_writer_and_preserves_input() {
	mut writer := Writer(discard)
	data := [u8(0), 127, 128, 255]
	expected := discard_input('\x00\x7f\x80\xff')
	assert writer.write(data[..2])! == 2
	assert writer.write(data[2..])! == 2
	assert writer.write(data)! == 4
	assert data == expected
}

fn test_discard_with_multi_writer() {
	mut writer := new_multi_writer(discard, Discard{})
	assert writer.write(discard_input('output'))! == 6
	assert writer.write([]u8{})! == 0
}

fn expected_bytes(text string) []u8 {
	// Assertions only read this view of the expected string.
	return unsafe { text.str.vbytes(text.len) }
}

struct MemWriter2 {
mut:
	data  []u8
	calls int
}

fn (mut w MemWriter2) write(buf []u8) !int {
	w.calls++
	w.data << buf
	return buf.len
}

fn test_write_string() {
	mut w := MemWriter2{}
	n := write_string(mut w, 'hello')!
	assert n == 5
	assert w.data == expected_bytes('hello')
	assert w.calls == 1
}

fn test_write_string_preserves_utf8_and_nul_bytes() {
	mut w := MemWriter2{}
	text := 'V\x00é🙂'
	assert write_string(mut w, text)! == text.len
	assert w.data == expected_bytes(text)
	assert w.calls == 1
}

fn test_write_string_passes_empty_input_to_writer() {
	mut w := MemWriter2{}
	assert write_string(mut w, '')! == 0
	assert w.data.len == 0
	assert w.calls == 1
}

struct WriteStringShortWriter {
mut:
	data  []u8
	calls int
}

fn (mut w WriteStringShortWriter) write(buf []u8) !int {
	w.calls++
	w.data << buf[..2]
	return 2
}

fn test_write_string_returns_short_write_without_retry() {
	mut w := WriteStringShortWriter{}
	assert write_string(mut w, 'hello')! == 2
	assert w.data == expected_bytes('he')
	assert w.calls == 1
}

struct WriteStringErrorWriter {
mut:
	calls int
}

fn (mut w WriteStringErrorWriter) write(_ []u8) !int {
	w.calls++
	return error_with_code('write blocked', 73)
}

fn test_write_string_propagates_writer_error() {
	mut w := WriteStringErrorWriter{}
	write_string(mut w, 'hello') or {
		assert err.msg() == 'write blocked'
		assert err.code() == 73
		assert w.calls == 1
		return
	}
	assert false, 'the writer error must propagate'
}

fn test_multi_writer_write_successful() {
	mut mw := new_multi_writer(&TestWriter{}, &TestWriter{})
	n := mw.write('0123456789'.bytes()) or {
		assert false
		return
	}
	assert n == 10
}

fn test_multi_writer_write_incomplete() {
	mut mw := new_multi_writer(&TestWriter{}, &TestIncompleteWriter{})
	_ := mw.write('0123456789'.bytes()) or { return }
	assert false
}

fn test_multi_writer_write_error() {
	mut mw := new_multi_writer(&TestWriter{}, &TestErrorWriter{}, &TestWriter{})
	_ := mw.write('0123456789'.bytes()) or { return }
	assert false
}

struct TestWriter {}

fn (mut w TestWriter) write(buf []u8) !int {
	return buf.len
}

struct TestIncompleteWriter {}

fn (mut w TestIncompleteWriter) write(buf []u8) !int {
	return if buf.len > 0 { buf.len - 1 } else { 0 }
}

struct TestErrorWriter {}

fn (mut w TestErrorWriter) write(buf []u8) !int {
	return error('error writer errored')
}
