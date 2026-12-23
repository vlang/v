module string_reader

import io

const expected_digits = '12345'.bytes()

fn literal_bytes(text string) []u8 {
	// The readers and comparisons only read these static string literals.
	return unsafe { text.str.vbytes(text.len) }
}

struct Buf {
pub:
	bytes []u8
mut:
	i int
}

struct TwoByteReader {
mut:
	data string
	pos  int
}

fn (mut b Buf) read(mut buf []u8) !int {
	if !(b.i < b.bytes.len) {
		return io.Eof{}
	}
	n := copy(mut buf, b.bytes[b.i..])
	b.i += n
	return n
}

fn (mut r TwoByteReader) read(mut buf []u8) !int {
	if r.pos >= r.data.len {
		return io.Eof{}
	}
	min := int_min(int_min(r.data.len - r.pos, 2), buf.len)
	for i in 0 .. min {
		buf[i] = r.data[r.pos]
		r.pos++
	}
	return min
}

fn chunked_string_reader(data string) StringReader {
	// Each refill reserves io.read_all_len bytes after the data already read.
	return StringReader.new(
		reader:       &TwoByteReader{ data: data }
		initial_size: io.read_all_len + data.len
	)
}

fn digit_reader(initial_size int) StringReader {
	return StringReader.new(
		reader:       &TwoByteReader{ data: '12345' }
		initial_size: initial_size
	)
}

fn free_chunked_reader(mut reader StringReader) {
	// The test owns the builder and no returned data escapes the test.
	unsafe { reader.free() }
}

fn read_from_reader_interface(mut r io.Reader, mut buf []u8) !int {
	return r.read(mut buf)
}

fn test_read_all() {
	mut reader := StringReader.new()

	if _ := reader.read_all(false) {
		assert false, 'should return io.Eof'
	} else {
		assert err is io.Eof
	}

	contents := 'test string'
	buf := Buf{
		bytes: literal_bytes(contents)
	}

	reader = StringReader.new(reader: buf, initial_size: io.read_all_len)
	data := reader.read_all(false)!

	assert data == contents
}

fn test_read_bytes() {
	mut reader := StringReader.new()

	if _ := reader.read_bytes(4) {
		assert false, 'should return io.Eof'
	} else {
		assert err.msg() == 'reader is not set'
	}

	buf := Buf{
		bytes: literal_bytes('12345678')
	}

	reader = StringReader.new(reader: buf, initial_size: buf.bytes.len)
	mut data := reader.read_bytes(4)!
	assert data == buf.bytes[..4]

	data = reader.read_bytes(4)!
	assert data == buf.bytes[4..8]
}

fn test_read_line() {
	mut reader := StringReader.new()

	if _ := reader.read_line() {
		assert false, 'should return io.Eof'
	} else {
		assert err is io.Eof
	}

	buf := Buf{
		bytes: literal_bytes('first line\r\nsecond line\n')
	}

	reader = StringReader.new(reader: buf, initial_size: io.read_all_len)

	assert reader.read_line()! == 'first line'
	assert reader.read_line()! == 'second line'
}

fn test_read_line_respects_max_len() {
	mut within := StringReader.new(source: '1234\r\n')
	assert within.read_line(max_len: 4)! == '1234'

	mut over := StringReader.new(source: '12345\n')
	if _ := over.read_line(max_len: 4) {
		assert false, 'read_line accepted a line above max_len'
	} else {
		assert err is io.ReadLineLimitError
	}

	mut eof := StringReader.new(source: '12345')
	if _ := eof.read_line(max_len: 4) {
		assert false, 'read_line accepted an unterminated line above max_len'
	} else {
		assert err is io.ReadLineLimitError
	}
}

fn test_from_string() {
	mut reader := StringReader.new(source: 'test')
	assert reader.read_all(false)! == 'test'

	if _ := reader.read_all(false) {
		assert false, 'should return Eof'
	} else {
		assert err is io.Eof
	}
}

fn test_read_from_source_read() {
	source := 'line 1\nline 2\n'
	mut reader := StringReader.new(source: source)
	mut buf := []u8{len: 100}
	read := reader.read(mut buf)!
	assert read == source.len
	assert buf[..read] == literal_bytes(source)
	if _ := reader.read(mut buf) {
		assert false, 'should return io.Eof'
	} else {
		assert err is io.Eof
	}
}

fn test_read_from_source_read_via_reader_interface() {
	source := 'line 1\nline 2\n'
	mut reader := StringReader.new(source: source)
	mut buf := []u8{len: 100}
	read := read_from_reader_interface(mut reader, mut buf)!
	assert read == source.len
	assert buf[..read] == literal_bytes(source)
	if _ := read_from_reader_interface(mut reader, mut buf) {
		assert false, 'should return io.Eof'
	} else {
		assert err is io.Eof
	}
}

fn test_from_string_read_byte_one_by_one() {
	mut reader := StringReader.new(source: 'test')
	assert reader.read_bytes(1)![0] == `t`
	assert reader.read_bytes(1)![0] == `e`
	assert reader.read_bytes(1)![0] == `s`
	assert reader.read_bytes(1)![0] == `t`

	if _ := reader.read_all(false) {
		assert false, 'should return Eof'
	} else {
		assert err is io.Eof
	}
}

fn test_from_string_and_reader() {
	buf := Buf{
		bytes: literal_bytes('buffer')
	}

	mut reader := StringReader.new(reader: buf, source: 'string')

	assert reader.read_all(false)! == 'stringbuffer'
}

fn test_flush() {
	mut reader := StringReader.new(source: 'flushed data')

	str := reader.flush()
	assert str == 'flushed data'

	assert reader.offset == 0
	assert reader.builder.len == 0
}

fn test_fill_buffer_true() {
	mut reader := digit_reader(io.read_all_len)
	defer { free_chunked_reader(mut reader) }
	assert reader.fill_buffer(true)! == 5
	assert reader.get_string() == '12345'
}

fn test_fill_buffer_false() {
	mut reader := digit_reader(io.read_all_len)
	defer { free_chunked_reader(mut reader) }
	assert reader.fill_buffer(false)! == 2
	assert reader.get_string() == '12'
}

fn test_fill_buffer_until() {
	mut reader := digit_reader(8)
	defer { free_chunked_reader(mut reader) }
	assert reader.fill_buffer_until(1)! == 1
	assert reader.builder.len == 1
	assert reader.fill_buffer_until(2)! == 2
	assert reader.builder.len == 3
	assert reader.fill_buffer_until(2)! == 2
	assert reader.builder.len == 5
	assert reader.get_string() == '12345'
}

fn test_fill_buffer_until_one() {
	mut reader := digit_reader(8)
	defer { free_chunked_reader(mut reader) }
	assert reader.fill_buffer_until(1)! == 1
	assert reader.builder.len == 1
	assert reader.fill_buffer_until(1)! == 1
	assert reader.builder.len == 2
	assert reader.fill_buffer_until(1)! == 1
	assert reader.builder.len == 3
	assert reader.fill_buffer_until(1)! == 1
	assert reader.builder.len == 4
	assert reader.fill_buffer_until(1)! == 1
	assert reader.builder.len == 5
	assert reader.get_string() == '12345'
}

fn test_fill_buffer_until_many() {
	mut reader := digit_reader(8)
	defer { free_chunked_reader(mut reader) }
	assert reader.fill_buffer_until(1)! == 1
	assert reader.builder.len == 1
	assert reader.fill_buffer_until(12)! == 4
	assert reader.builder.len == 5
	assert reader.fill_buffer_until(123) or { -1 } == -1
	assert reader.builder.len == 5
	assert reader.get_string() == '12345'
}

fn test_read_all_bytes_false() {
	mut reader := chunked_string_reader('12345')
	defer { free_chunked_reader(mut reader) }
	assert reader.read_all_bytes(false)! == expected_digits[..2]
	assert reader.read_all_bytes(false)! == expected_digits[2..4]
	assert reader.read_all_bytes(false)! == expected_digits[4..]
}

fn test_read_all_bytes_true() {
	mut reader := chunked_string_reader('12345')
	defer { free_chunked_reader(mut reader) }
	assert reader.read_all_bytes(false)! == expected_digits[..2]
	assert reader.read_all_bytes(true)! == expected_digits[2..]
}

fn test_read_all_false() {
	mut reader := chunked_string_reader('12345')
	defer { free_chunked_reader(mut reader) }
	assert reader.read_all(false)! == '12'
	assert reader.read_all(false)! == '34'
	assert reader.read_all(false)! == '5'
}

fn test_read_all_true() {
	mut reader := chunked_string_reader('12345')
	defer { free_chunked_reader(mut reader) }
	assert reader.read_all(false)! == '12'
	assert reader.read_all(true)! == '345'
}

fn test_read_bytes_1() {
	mut reader := digit_reader(8)
	defer { free_chunked_reader(mut reader) }
	assert reader.read_bytes(1)! == expected_digits[..1]
	assert reader.read_bytes(2)! == expected_digits[1..3]
	assert reader.read_bytes(2)! == expected_digits[3..]
	assert reader.read_bytes(2) or { [u8(255)] } == [u8(255)]
}

fn test_read_bytes_many() {
	mut reader := digit_reader(8)
	defer { free_chunked_reader(mut reader) }
	assert reader.read_bytes(1)! == expected_digits[..1]
	assert reader.builder.len == 1
	assert reader.offset == 1
	assert reader.read_bytes(123)! == expected_digits[1..]
	assert reader.builder.len == 5
	assert reader.offset == 5
}

fn test_read_string() {
	mut reader := digit_reader(8)
	defer { free_chunked_reader(mut reader) }
	assert reader.read_string(1)! == '1'
	assert reader.read_string(2)! == '23'
	assert reader.read_string(3)! == '45'
}

fn test_read() {
	mut reader := digit_reader(8)
	defer { free_chunked_reader(mut reader) }
	mut o1 := []u8{len: 1}
	mut o5 := []u8{len: 5}
	mut res := reader.read(mut o1)!
	assert res == 1
	assert o1[..res] == expected_digits[..1]
	res = reader.read(mut o5)!
	assert res == 4
	assert o5[..res] == expected_digits[1..]
}

fn test_read_many() {
	mut reader := digit_reader(8)
	defer { free_chunked_reader(mut reader) }
	mut o4 := []u8{len: 4}
	mut res := reader.read(mut o4)!
	assert res == 4
	assert o4[..res] == expected_digits[..4]
	res = reader.read(mut o4)!
	assert res == 1
	assert o4[..res] == expected_digits[4..]
	res = reader.read(mut o4) or { -1 }
	assert res == -1
	assert o4 == [u8(53), 50, 51, 52]
}

fn test_read_line_2() {
	mut reader := chunked_string_reader('12345\n67890')
	defer { free_chunked_reader(mut reader) }
	assert reader.read_line()! == '12345'
	assert reader.read_line()! == '67890'
}

fn test_read_line_3() {
	mut reader := chunked_string_reader('12345\t67890')
	defer { free_chunked_reader(mut reader) }
	assert reader.read_line(delim: `\t`)! == '12345'
	assert reader.read_line()! == '67890'
}

fn test_read_line_4() {
	mut reader := chunked_string_reader('12345\t67890')
	defer { free_chunked_reader(mut reader) }
	assert reader.read_line(delim: `\t`)! == '12345'
	assert reader.read_line(delim: `\t`)! == '67890'
}

fn test_read_line_5() {
	mut reader := chunked_string_reader('\n12345\n67890')
	defer { free_chunked_reader(mut reader) }
	assert reader.read_line()! == ''
	assert reader.read_line()! == '12345'
	assert reader.read_line()! == '67890'
}

fn test_read_line_6() {
	mut reader := chunked_string_reader('\r\n12345\r\n67890')
	defer { free_chunked_reader(mut reader) }
	assert reader.read_line()! == ''
	assert reader.read_line()! == '12345'
	assert reader.read_line()! == '67890'
}

fn test_read_line_7() {
	mut reader := chunked_string_reader('1234567890')
	defer { free_chunked_reader(mut reader) }
	assert reader.read_line(delim: `6`)! == '12345'
	assert reader.read_line(delim: `6`)! == '7890'
	assert reader.read_line() or { '777' } == '777'
}

fn test_read_line_8() {
	mut reader := chunked_string_reader('12345\r\n67890')
	defer { free_chunked_reader(mut reader) }
	assert reader.read_bytes(6)! == [u8(49), 50, 51, 52, 53, 13]
	reader.read_line()! // \n
	assert reader.read_line()! == '67890'
}

fn test_write_and_get_data() {
	mut reader := StringReader.new()
	assert reader.write(expected_digits)! == expected_digits.len
	assert reader.get_string() == '12345'
	mut data := reader.get_data()
	assert data == expected_digits
	// get_data returns a copy, so changing it must not change the buffer.
	data[0] = `9`
	assert reader.get_string() == '12345'
}

fn test_read_empty_buffer_returns_zero() {
	mut reader := StringReader.new(source: '12345')
	mut empty := []u8{}
	assert reader.read(mut empty)! == 0
	assert reader.offset == 0
}
