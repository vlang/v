module io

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
