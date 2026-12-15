module io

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
