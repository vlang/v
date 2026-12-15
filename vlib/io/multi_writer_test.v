module io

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
