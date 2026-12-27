module io

import os
import rand
import time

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
	data := copy_fixture_bytes('123123123123123123123123123123')
	res := read_all(reader: Buf{ bytes: data }) or {
		assert false
		''.bytes()
	}
	assert res == data
}

fn test_read_all_huge() {
	block := copy_fixture_bytes('123').repeat(1_000)
	data := block.repeat(100)
	// Repeating the block creates an independent buffer.
	unsafe { block.free() }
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
			return copy_bytes(mut buf, copy_fixture_bytes('hello'))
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
	assert res == expected_bytes('hello')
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
	block := copy_fixture_bytes(line).repeat(lines_per_block)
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
	mut r := new_buffered_reader(reader: Buf{ bytes: copy_fixture_bytes(text) }, cap: 32)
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
	mut r := new_buffered_reader(reader: Buf{ bytes: copy_fixture_bytes(text) }, cap: 2)
	assert r.read_line()! == '12345'
	assert r.read_line()! == '67890'
	if _ := r.read_line() {
		assert false
	}
	assert r.end_of_stream()
}

fn test_totalread_read() {
	text := 'Some testing text'
	mut r := new_buffered_reader(reader: Buf{ bytes: copy_fixture_bytes(text) }, cap: 32)

	mut buf := []u8{len: text.len}
	total := r.read(mut buf) or {
		assert false
		panic('bad')
	}

	assert r.total_read == total
}

fn test_buffered_reader_retries_zero_length_reads() {
	data := copy_fixture_bytes('Some testing text')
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
	mut r := new_buffered_reader(reader: Buf{ bytes: copy_fixture_bytes(text) }, cap: 32)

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
	mut r := new_buffered_reader(reader: Buf{ bytes: copy_fixture_bytes(text) }, cap: 32)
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
	assert buf == expected_bytes('hello world')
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
	assert buf == expected_bytes('hello')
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
	assert drain(mut l) == expected_bytes('abcd')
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
	assert drain(mut Reader(tr)) == expected_bytes('hi')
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
	assert drain(mut Reader(m)) == expected_bytes('abcd')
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
	assert drain(mut Reader(s)) == expected_bytes('abcde')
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
	assert rest == expected_bytes('z')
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
	assert buf == expected_bytes('abxxxxxx')
	assert section.read(mut buf)! == 2
	assert buf.len == 8
	assert buf == expected_bytes('abxxxxxx')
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

const test_invalid_reader_counts = [-1, 5]!

fn test_reader_combinators_reject_invalid_counts() {
	for count in test_invalid_reader_counts {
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

struct TestStringReader {
	data []u8
mut:
	place int
}

fn (mut s TestStringReader) read(mut buf []u8) !int {
	$if debug {
		eprintln('>>>> TestStringReader.read output buf.len: ${buf.len}')
	}
	// An exhausted input returns zero bytes to exercise the buffered reader's retries.
	read := copy_bytes(mut buf, s.data[s.place..])
	s.place += read
	return read
}

fn matches_one_byte_at_a_time(data []u8, capacity int, mut buf []u8) bool {
	mut stream := new_buffered_reader(reader: TestStringReader{ data: data }, cap: capacity)

	mut i := 0
	for {
		z := stream.read(mut buf) or { break }
		if z != 1 || i >= data.len || buf[0] != data[i] {
			return false
		}
		$if debug {
			println('capacity: ${capacity}, i: ${i}, buf: ${buf} | z: ${z}')
		}
		i++
	}
	return i == data.len
}

fn check_reader_capacities(inputs [][]u8, start int, end int) []bool {
	mut buf := [1]u8{}
	mut results := []bool{cap: (end - start) * inputs.len}
	for capacity in start .. end {
		for input in inputs {
			results << matches_one_byte_at_a_time(input, capacity, mut buf)
		}
	}
	return results
}

// test_reading_from_a_string checks byte-by-byte reads across a range of buffer capacities.
pub fn test_reading_from_a_string() {
	inputs := [copy_fixture_bytes('a'), copy_fixture_bytes('ab'), copy_fixture_bytes('abc'),
		copy_fixture_bytes('abcde'), []u8{len: 1000, init: `x`}]!
	// Keep each reader local to its worker and report assertions in capacity order.
	mut workers := []thread []bool{cap: 4}
	for start := 1; start < 1000; start += 250 {
		end := if start + 250 < 1000 { start + 250 } else { 1000 }
		workers << spawn check_reader_capacities(inputs[..], start, end)
	}
	mut capacity := 1
	for worker in workers {
		results := worker.wait()
		for i, ok in results {
			assert ok, 'capacity ${capacity}, input of ${inputs[i % inputs.len].len} bytes'
			if (i + 1) % inputs.len == 0 {
				capacity++
			}
		}
	}
}

// test_buffered_reader_readline checks line splitting and end of input with a custom reader.
pub fn test_buffered_reader_readline() {
	text := 'hello\nworld'
	want := text.split_into_lines()
	mut stream := new_buffered_reader(
		reader: TestStringReader{ data: copy_fixture_bytes(text) }
		cap:    32
	)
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
	data := copy_fixture_bytes('abcdefg')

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
	data := copy_fixture_bytes('abcdefg')
	_ = bw.write(data)!

	if _ := bw.flush() {
		assert false
	} else {
		assert err.msg() == 'forced write failure'
	}
	assert fw.result == expected_bytes('abc')
	assert bw.buffered() == 4
	assert bw.buf[..bw.buffered()] == expected_bytes('defg')

	bw.flush()!
	assert bw.buffered() == 0
	assert fw.result == data
}

fn test_write_returns_error_for_zero_progress_writes() {
	mut zw := ZeroProgressWriter{}
	mut bw := new_buffered_writer(writer: &zw, cap: 4)!

	if _ := bw.write(copy_fixture_bytes('12345')) {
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
	n := mw.write(copy_fixture_bytes('0123456789')) or {
		assert false
		return
	}
	assert n == 10
}

fn test_multi_writer_write_incomplete() {
	mut mw := new_multi_writer(&TestWriter{}, &TestIncompleteWriter{})
	_ := mw.write(copy_fixture_bytes('0123456789')) or { return }
	assert false
}

fn test_multi_writer_write_error() {
	mut mw := new_multi_writer(&TestWriter{}, &TestErrorWriter{}, &TestWriter{})
	_ := mw.write(copy_fixture_bytes('0123456789')) or { return }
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

// Distinct bytes make a read from the wrong offset visible.
const reader_input = [u8(0), 255, 1, 128, 2, 127, 3, 126, 4, 125, 5, 124, 6, 123, 7, 122]
const short_reader_input = copy_fixture_bytes('abc')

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
	mut res := [16]u8{}
	r := br.read(mut res)!
	assert r == 16
	for i, _ in res {
		assert data[i] == res[i]
	}
}

fn test_empty() {
	data := []u8{}
	mut br := new_array_buffered_reader(data, 32)
	mut res := [16]u8{}
	br.read(mut res) or { assert err is Eof }
}

fn test_peek_basic() {
	data := reader_input
	mut br := new_array_buffered_reader(data, 32)
	mut p := br.peek(4)!
	for i, _ in p {
		assert data[i] == p[i]
	}

	mut read := [2]u8{}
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
	mut res := [8]u8{}
	r := br.read(mut res)!
	assert r == 8
	for i, _ in res {
		assert data[i] == res[i]
	}
}

fn test_buffered_counts_only_unread_bytes_already_in_memory() {
	mut reader := new_array_buffered_reader(copy_fixture_bytes('abcdef'), 4)
	defer { reader.free() }
	assert reader.buffered() == 0
	assert reader.peek(2)! == expected_bytes('ab')
	assert reader.buffered() == 4
	mut buf := [2]u8{}
	assert reader.read(mut buf)! == 2
	assert reader.buffered() == 2
	assert reader.read(mut buf)! == 2
	assert reader.buffered() == 0
	assert reader.read(mut buf)! == 2
	assert buf[..] == expected_bytes('ef')
}

fn test_peek_refill_buffer() {
	data := reader_input
	mut br := new_array_buffered_reader(data, 6)
	mut p := br.peek(4)!
	for i, _ in p {
		assert data[i] == p[i]
	}

	mut read := [4]u8{}
	br.read(mut read)!

	p = br.peek(4)!
	for i, _ in p {
		assert data[i + 4] == p[i]
	}
}

fn test_peek_reaches_eof() {
	data := reader_input[..8]
	mut br := new_array_buffered_reader(data, 6)
	mut res := [4]u8{}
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
	data := copy_fixture_bytes('abcdefgh\n')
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
	mut within := new_one_byte_buffered_reader(copy_fixture_bytes('1234\r\n'), 8)
	assert within.read_line(max_len: 4)! == '1234'

	mut over := new_one_byte_buffered_reader(copy_fixture_bytes('12345\n'), 8)
	if _ := over.read_line(max_len: 4) {
		assert false, 'read_line accepted a line above max_len'
	} else {
		assert err is ReadLineLimitError
	}

	mut eof := new_one_byte_buffered_reader(copy_fixture_bytes('12345'), 8)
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
	assert reader.peek(4)! == expected_bytes('abc')
}

// SmallChunkReader serves its input in small fixed chunks, forcing the
// BufferedReader to refill mid-line.
struct SmallChunkReader {
mut:
	chunks [][]u8
}

fn (mut c SmallChunkReader) read(mut buf []u8) !int {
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
	mut cr := SmallChunkReader{
		chunks: [copy_fixture_bytes('ab\nc'), copy_fixture_bytes('d\nef'),
			copy_fixture_bytes('\ngh\n')]
	}
	mut br := new_buffered_reader(reader: cr, cap: 8)
	defer {
		br.free()
	}
	mut it := br.lines()
	assert collect_lines(mut it) == ['ab', 'cd', 'ef', 'gh']
}

fn test_lines_iterator_last_line_without_newline() {
	mut cr := SmallChunkReader{
		chunks: [copy_fixture_bytes('one\ntwo')]
	}
	mut br := new_buffered_reader(reader: cr, cap: 8)
	defer {
		br.free()
	}
	mut it := br.lines()
	assert collect_lines(mut it) == ['one', 'two']
}

fn test_lines_iterator_crlf_and_empty_input() {
	mut cr := SmallChunkReader{
		chunks: [copy_fixture_bytes('a\r\nb\r\n')]
	}
	mut br := new_buffered_reader(reader: cr, cap: 8)
	defer {
		br.free()
	}
	mut it := br.lines()
	assert collect_lines(mut it) == ['a', 'b']

	mut empty := SmallChunkReader{}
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
	b.put_bytes(copy_fixture_bytes('hi'))
	assert b.remaining() == 1 + 2 + 2 + 4 + 4 + 8 + 8 + 2
	b.flip()
	assert b.get_u8()! == 0xAB
	assert b.get_u16_be()! == 0x1234
	assert b.get_u16_le()! == 0x5678
	assert b.get_u32_be()! == 0xDEADBEEF
	assert b.get_u32_le()! == 0xCAFEBABE
	assert b.get_u64_be()! == 0x0123456789ABCDEF
	assert b.get_u64_le()! == 0xFEDCBA9876543210
	assert b.get_bytes(2)! == expected_bytes('hi')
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

const test_buffer_widths = [1, 2, 4, 8]!
const test_underflow_lengths = [-1, 2147483647, 3]!

fn test_byte_buffer_underflow_does_not_consume() {
	mut b := new_byte_buffer(0)
	for width in test_buffer_widths {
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
	for n in test_underflow_lengths {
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
		data: copy_fixture_bytes('hello world')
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
	data := copy_fixture_bytes('abcdef')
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
		data: copy_fixture_bytes('abcdefghij')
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
	// Readers, writers and assertions only read these static strings.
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

const test_nonpositive_copy_limits = [i64(0), -1]!

fn test_copy_n_nonpositive_is_noop() {
	for n in test_nonpositive_copy_limits {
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

const test_invalid_copy_read_counts = [-1, 32 * 1024 + 1]!

fn test_copy_rejects_invalid_read_counts() {
	for variant in 0 .. 3 {
		for count in test_invalid_copy_read_counts {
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

const test_invalid_copy_write_counts = [-1, 0, 5]!

fn test_copy_rejects_invalid_write_counts() {
	for variant in 0 .. 3 {
		for count in test_invalid_copy_write_counts {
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

const test_immediate_errors = [true, false]!

fn test_copy_preserves_reader_errors() {
	for variant in 0 .. 3 {
		for immediate in test_immediate_errors {
			mut src := CopyErrorReader{ immediate: immediate }
			mut dst := MemWriter{}
			if _ := run_copy_variant(variant, mut dst, mut src) {
				assert false, 'reader error must propagate'
			} else {
				assert err.msg() == 'copy reader failure'
				assert err.code() == 91
			}
			expected := if immediate { '' } else { 'ab' }
			assert dst.data == copy_fixture_bytes(expected)
		}
	}
}

fn test_buffered_copy_preserves_reader_error() {
	mut src := new_buffered_reader(reader: CopyErrorReader{}, cap: 4)
	mut dst := MemWriter{}
	cp(mut src, mut dst) or {
		assert err.code() == 91
		assert dst.data == expected_bytes('ab')
		assert !src.end_of_stream()
		return
	}
	assert false, 'buffered copy must report a failed read'
}

fn test_buffered_read_line_rejects_partial_line_on_error() {
	mut src := new_buffered_reader(reader: CopyErrorReader{}, cap: 4)
	if line := src.read_line() {
		assert false, 'returned a truncated line: ${line}'
	} else {
		assert err.code() == 91
		assert !src.end_of_stream()
	}
}

fn test_buffered_read_byte_can_retry_after_error() {
	mut src := new_buffered_reader(reader: OpsRecoveringReader{}, cap: 4)
	if _ := src.read_byte() {
		assert false, 'read_byte must report a failed read'
	} else {
		assert err.msg() == 'recoverable reader failure'
		assert !src.end_of_stream()
	}
	assert src.read_byte()! == `a`
}

fn test_peek_error_keeps_unread_bytes() {
	mut src := new_buffered_reader(reader: CopyErrorReader{}, cap: 4)
	assert src.read_byte()! == `a`
	if _ := src.peek(2) {
		assert false, 'peek must report a failed refill'
	} else {
		assert err.code() == 91
	}
	assert !src.end_of_stream()
	assert src.total_read == 1
	assert src.read_byte()! == `b`
}

fn test_peek_stops_refilling_once_request_is_satisfied() {
	mut src := new_one_byte_buffered_reader(expected_bytes('abc'), 4)
	assert src.peek(2)! == expected_bytes('ab')
	assert src.buffered() == 2
	assert !src.end_of_stream()
}

fn test_cp_preserves_reader_error() {
	mut src := CopyErrorReader{}
	mut dst := MemWriter{}
	cp(mut src, mut dst) or {
		assert err.code() == 91
		assert dst.data == copy_fixture_bytes('ab')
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
		w.write(copy_fixture_bytes('hello')) or {}
		w.close()
	}(w)
	data := read_all(ReadAllConfig{ reader: r, read_to_end_of_stream: true }) or { panic(err) }
	assert data == expected_bytes('hello')
	r.close()
}

fn test_pipe_write_after_reader_close() {
	r, w := pipe()
	r.close()
	if _ := w.write(copy_fixture_bytes('x')) {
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
	spawn pipe_test_write(w, copy_fixture_bytes('abcdef'), started, done)
	_ = <-started
	// The writer releases the state lock when it waits for the first read.
	watch := time.new_stopwatch()
	for {
		r.state.mu.lock()
		pending := r.state.buf.len
		r.state.mu.unlock()
		if pending > 0 {
			break
		}
		select {
			result := <-done {
				assert false, 'write returned before its bytes were read: ${result}'
				return
			}
			time.millisecond {
			}
		}
		if watch.elapsed() >= 5 * time.second {
			panic('pipe writer did not publish its bytes')
		}
	}
	mut prefix := [2]u8{}
	assert r.read(mut prefix)! == 2
	assert prefix[..] == expected_bytes('ab')
	pipe_test_expect_waiting(done)
	mut suffix := [8]u8{}
	assert r.read(mut suffix)! == 4
	assert suffix[..4] == expected_bytes('cdef')
	assert pipe_test_wait_write(done) == PipeWriteResult{ count: 6 }
}

fn test_pipe_reader_first_close_error_reaches_writers() {
	r, w := pipe()
	r.close_with_error(error('first reader error'))
	r.close_with_error(error('second reader error'))
	r.close()
	if _ := w.write(copy_fixture_bytes('x')) {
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
	mut buf := [1]u8{}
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
	mut buf := [1]u8{}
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
	spawn pipe_test_write(w, copy_fixture_bytes('abcd'), started, done)
	_ = <-started
	mut prefix := [1]u8{}
	assert r.read(mut prefix)! == 1
	assert prefix[0] == `a`
	spawn pipe_test_write(w, copy_fixture_bytes('ef'), started, done)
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
	spawn pipe_test_write(w, copy_fixture_bytes('abcd'), started, done)
	_ = <-started
	mut prefix := [1]u8{}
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
	mut buf := [1]u8{}
	if _ := r.read(mut buf) {
		done <- 'unexpected data'
	} else {
		done <- err.msg()
	}
}

const test_reader_close_modes = [false, true]!

fn test_pipe_close_wakes_all_readers() {
	for close_reader in test_reader_close_modes {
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
	spawn pipe_test_write(w, copy_fixture_bytes('ABCD'), started, done)
	spawn pipe_test_write(w, copy_fixture_bytes('wxyz'), started, done)
	mut all := [8]u8{}
	mut byte := [1]u8{}
	for i in 0 .. all.len {
		assert r.read(mut byte)! == 1
		all[i] = byte[0]
	}
	assert all[..].bytestr() in ['ABCDwxyz', 'wxyzABCD']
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

fn test_string_reader() {
	mut r := new_string_reader('hello')
	mut buf := []u8{len: 3}
	n := r.read(mut buf) or { 0 }
	assert n == 3
	assert buf.bytestr() == 'hel'
	assert r.len() == 2
	r.reset('world')
	assert r.len() == 5
}

fn test_string_reader_returns_eof_when_exhausted() {
	mut r := new_string_reader('ab')
	mut buf := []u8{len: 1}
	assert r.read(mut buf)! == 1
	assert buf[0] == `a`
	assert r.read(mut buf)! == 1
	assert buf[0] == `b`
	r.read(mut buf) or {
		assert err is Eof
		return
	}
	assert false, 'expected Eof after StringReader is exhausted'
}

fn test_string_reader_composes_with_multi_reader_and_read_all() {
	mut m := multi_reader([Reader(new_string_reader('a')), Reader(new_string_reader('b'))])
	data := read_all(ReadAllConfig{ reader: m })!
	assert data.bytestr() == 'ab'
}

fn test_bytes_reader() {
	mut r := new_bytes_reader([u8(0), 0xff, `a`, `b`])
	mut buf := []u8{len: 3}
	n := r.read(mut buf) or { 0 }
	assert n == 3
	assert buf[0] == 0 && buf[1] == 0xff && buf[2] == `a`
	assert r.len() == 1
	r.reset([u8(9), 8])
	assert r.len() == 2
}

fn test_bytes_reader_returns_eof_when_exhausted() {
	mut r := new_bytes_reader([u8(7)])
	mut buf := []u8{len: 1}
	assert r.read(mut buf)! == 1
	assert buf[0] == 7
	r.read(mut buf) or {
		assert err is Eof
		return
	}
	assert false, 'expected Eof after BytesReader is exhausted'
}

fn test_bytes_reader_read_all_binary() {
	data := [u8(0), 1, 0, 0xff, 254]
	mut r := new_bytes_reader(data)
	assert read_all(ReadAllConfig{ reader: r })! == data
}

fn test_bytes_reader_read_from() {
	mut r := new_bytes_reader([u8(0), 1, 2, 3, 0xff])
	mut buf := []u8{len: 3}
	assert r.read_from(2, mut buf)! == 3
	assert buf[0] == 2 && buf[1] == 3 && buf[2] == 0xff
	assert r.read_from(4, mut buf)! == 1
	assert buf[0] == 0xff
	// Random access does not move the sequential position.
	assert r.read(mut buf)! == 3
	assert buf[0] == 0 && buf[1] == 1 && buf[2] == 2
	// Reading at or past the end returns Eof.
	for pos in [u64(5), 100, max_u64] {
		if n := r.read_from(pos, mut buf) {
			assert false, 'read ${n} bytes at ${pos}, expected Eof'
		} else {
			assert err is Eof
		}
	}
	// An empty buffer reads nothing, even at the end.
	mut empty := []u8{}
	assert r.read_from(5, mut empty)! == 0
}

fn test_empty_read_is_a_noop_for_every_reader() {
	mut empty := []u8{}
	mut limited := limited_reader(new_string_reader('abc'), 2)
	assert limited.read(mut empty)! == 0
	mut limited_buf := []u8{len: 2}
	assert limited.read(mut limited_buf)! == 2
	assert limited_buf == expected_bytes('ab')

	mut multi := multi_reader([Reader(new_string_reader('abc'))])
	assert multi.read(mut empty)! == 0
	mut multi_buf := []u8{len: 2}
	assert multi.read(mut multi_buf)! == 2
	assert multi_buf == expected_bytes('ab')

	mut str_reader := new_string_reader('abc')
	assert str_reader.read(mut empty)! == 0
	assert str_reader.len() == 3

	mut section := section_reader(new_string_reader('abc'), 2)
	assert section.read(mut empty)! == 0
	mut section_buf := []u8{len: 2}
	assert section.read(mut section_buf)! == 2
	assert section_buf == expected_bytes('ab')

	mut buffered := new_array_buffered_reader(copy_fixture_bytes('abc'), 4)
	defer { buffered.free() }
	assert buffered.read(mut empty)! == 0
	assert buffered.buffered() == 0
}

fn test_peek_returns_only_buffer_capacity() {
	mut br := new_array_buffered_reader(copy_fixture_bytes('abcdefgh'), 4)
	defer { br.free() }
	// Asking for more than the buffer can hold returns what fits, not an error.
	assert br.peek(6)! == expected_bytes('abcd')
	assert br.buffered() == 4
}

fn test_buffered_read_byte_after_end_of_stream() {
	mut br := new_array_buffered_reader(copy_fixture_bytes('x'), 4)
	defer { br.free() }
	assert br.read_byte()! == `x`
	br.read_byte() or { assert err is Eof }
	// The stream is already known to be over; a later attempt must report Eof
	// again instead of trying to refill forever.
	br.read_byte() or { assert err is Eof }
	assert br.end_of_stream()
}

fn test_read_line_limit_error_message() {
	mut br := new_array_buffered_reader(copy_fixture_bytes('12345'), 8)
	defer { br.free() }
	if _ := br.read_line(max_len: 4) {
		assert false, 'read_line accepted a line above max_len'
	} else {
		assert err is ReadLineLimitError
		assert err.msg() == 'io.BufferedReader.read_line: line exceeds the configured maximum length'
	}
}

fn test_buffered_writer_flush_empty_buffer_is_noop() {
	mut aw := ArrayWriter{}
	mut bw := new_buffered_writer(writer: &aw, cap: 4)!
	bw.flush()!
	assert aw.result.len == 0
	assert bw.buffered() == 0
	assert bw.available() == 4
}

fn test_flush_rejects_zero_progress_writer() {
	mut zw := ZeroProgressWriter{}
	mut bw := new_buffered_writer(writer: &zw, cap: 4)!
	assert bw.write(copy_fixture_bytes('abc'))! == 3
	if _ := bw.flush() {
		assert false, 'flush must reject a writer that makes no progress'
	} else {
		assert err.msg() == 'writer returned an invalid number of bytes while flushing'
	}
	// Nothing was accepted, so the data stays buffered.
	assert bw.buffered() == 3
}

fn test_byte_buffer_compact_without_consumed_bytes_is_noop() {
	mut b := new_byte_buffer(4)
	b.put_bytes(expected_bytes('abc'))
	b.compact()
	assert b.len() == 3
	assert b.remaining() == 3
	assert b.get_bytes(3)! == expected_bytes('abc')
}

fn test_not_expected_reports_cause_and_code() {
	err := NotExpected{
		cause: 'boom'
		code:  7
	}
	assert err.msg() == 'boom'
	assert err.code() == 7
}

struct GrowThenZeroReader {
	data []u8
mut:
	pos int
}

fn (mut r GrowThenZeroReader) read(mut buf []u8) !int {
	if r.pos >= r.data.len {
		return 0
	}
	n := copy_bytes(mut buf, r.data[r.pos..])
	r.pos += n
	return n
}

fn test_read_any_grows_buffer_and_stops_on_zero_read() {
	// 10250 bytes: the first read fills the initial 10240 byte buffer, so
	// read_any has to grow it before the trailing bytes can be read.
	data := copy_fixture_bytes('ab').repeat(5_125)
	mut r := GrowThenZeroReader{
		data: data
	}
	res := read_any(mut r)!
	assert res.len == data.len
	assert res == data
}

fn test_cp_retries_short_writes_before_reading_again() {
	mut src := new_bytes_reader('hello world'.bytes())
	mut dst := MemWriter{ max_write: 3 }
	cp(mut src, mut dst, buffer_size: 5)!
	assert dst.data.bytestr() == 'hello world'
}

fn test_cp_rejects_stalled_writer() {
	mut src := new_bytes_reader('abc'.bytes())
	mut dst := CopyCountWriter{ count: 0 }
	cp(mut src, mut dst) or {
		assert err.msg().contains('write')
		return
	}
	assert false, 'a zero-byte write must fail'
}

fn test_copy_accepts_file_eof() {
	mut src := os.open(@FILE)!
	defer { src.close() }
	mut dst := MemWriter{}
	expected := os.read_bytes(@FILE)!
	n := copy(mut dst, mut src) or {
		assert false, 'copy returned ${err} after ${dst.data.len} bytes'
		return
	}
	assert n == expected.len
	assert dst.data == expected
}

fn test_copy_n_reports_early_file_eof() {
	mut src := os.open(@FILE)!
	defer { src.close() }
	mut dst := MemWriter{}
	size := os.file_size(@FILE)
	if _ := copy_n(mut dst, mut src, i64(size) + 1) {
		assert false, 'the file is shorter than requested'
	} else {
		assert err.msg().contains('unexpected EOF')
		assert dst.data.len == size
	}
}

fn test_multi_reader_continues_after_file_eof() {
	mut src := os.open(@FILE)!
	defer { src.close() }
	m := multi_reader([Reader(src), Reader(new_string_reader('tail'))])
	data := read_all(reader: m)!
	assert data.len == os.file_size(@FILE) + 4
	assert data[data.len - 4..].bytestr() == 'tail'
}
