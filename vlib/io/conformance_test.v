// Compile-time conformance checks for the unified io interface hierarchy.
// Passing a value to a function that takes an interface verifies conformance
// at compile time, without constructing or running any streams at runtime.
// This is a standalone test program so it can import io.fs as well as io.
import bytes
import io
import io.fs
import os
import strings

fn as_reader(v io.Reader) {
	_ = v
}

fn as_writer(v io.Writer) {
	_ = v
}

fn as_seeker(v io.Seeker) {
	_ = v
}

fn as_closer(v io.Closer) {
	_ = v
}

fn as_flusher(v io.Flusher) {
	_ = v
}

fn as_peeker(v io.Peeker) {
	_ = v
}

fn as_byte_reader(v io.ByteReader) {
	_ = v
}

fn as_string_writer(v io.StringWriter) {
	_ = v
}

fn as_resetter(v io.Resetter) {
	_ = v
}

fn as_sized(v io.Sized) {
	_ = v
}

fn as_bytes(v io.Bytes) {
	_ = v
}

fn as_random_reader(v io.RandomReader) {
	_ = v
}

fn as_random_writer(v io.RandomWriter) {
	_ = v
}

fn as_reader_writer(v io.ReaderWriter) {
	_ = v
}

fn as_read_closer(v io.ReadCloser) {
	_ = v
}

fn as_write_closer(v io.WriteCloser) {
	_ = v
}

fn as_read_write_closer(v io.ReadWriteCloser) {
	_ = v
}

fn as_read_write_seeker(v io.ReadWriteSeeker) {
	_ = v
}

fn as_read_write_seek_closer(v io.ReadWriteSeekCloser) {
	_ = v
}

fn as_random_read_writer(v io.RandomReadWriter) {
	_ = v
}

fn as_fs_file(v fs.File) {
	_ = v
}

fn as_fs_read_dir_file(v fs.ReadDirFile) {
	_ = v
}

fn as_fs_fs(v fs.FS) {
	_ = v
}

fn test_os_file_conformance() {
	mut f := os.File{}
	as_reader(f)
	as_writer(f)
	as_seeker(f)
	as_closer(f)
	as_string_writer(f)
	as_random_reader(f)
	as_reader_writer(f)
	as_read_closer(f)
	as_write_closer(f)
	as_read_write_closer(f)
	as_read_write_seeker(f)
	as_read_write_seek_closer(f)
}

fn test_bytes_buffer_conformance() {
	mut b := bytes.Buffer{}
	as_reader(b)
	as_writer(b)
	as_seeker(b)
	as_closer(b)
	as_byte_reader(b)
	as_peeker(b)
	as_resetter(b)
	as_sized(b)
	as_bytes(b)
	as_random_reader(b)
	as_random_writer(b)
	as_reader_writer(b)
	as_read_closer(b)
	as_write_closer(b)
	as_read_write_closer(b)
	as_read_write_seeker(b)
	as_read_write_seek_closer(b)
	as_random_read_writer(b)
}

fn test_bytes_reader_conformance() {
	mut r := bytes.Reader{}
	as_reader(r)
	as_seeker(r)
	as_closer(r)
	as_byte_reader(r)
	as_peeker(r)
	as_sized(r)
	as_bytes(r)
	as_random_reader(r)
	as_read_closer(r)
}

fn test_io_bytes_reader_conformance() {
	mut r := io.BytesReader{}
	as_reader(r)
	as_seeker(r)
	as_closer(r)
	as_byte_reader(r)
	as_peeker(r)
	as_sized(r)
	as_bytes(r)
	as_random_reader(r)
	as_read_closer(r)
}

fn test_io_string_reader_conformance() {
	mut r := io.StringReader{}
	as_reader(r)
	as_seeker(r)
	as_closer(r)
	as_byte_reader(r)
	as_peeker(r)
	as_sized(r)
	as_bytes(r)
	as_random_reader(r)
	as_read_closer(r)
}

fn test_io_byte_buffer_conformance() {
	mut b := io.ByteBuffer{}
	as_reader(b)
	as_writer(b)
	as_seeker(b)
	as_closer(b)
	as_peeker(b)
	as_resetter(b)
	as_sized(b)
	as_bytes(b)
	as_random_reader(b)
	as_random_writer(b)
	as_reader_writer(b)
	as_read_closer(b)
	as_write_closer(b)
	as_read_write_closer(b)
	as_read_write_seeker(b)
	as_read_write_seek_closer(b)
	as_random_read_writer(b)
}

fn test_buffered_conformance() {
	mut r := io.new_buffered_reader(reader: io.new_string_reader(''))
	as_reader(r)
	as_peeker(r)
	as_byte_reader(r)
	mut w := io.new_buffered_writer(writer: io.discard)!
	as_writer(w)
	as_flusher(w)
	as_resetter(w)
}

fn test_pipe_conformance() {
	mut r, mut w := io.pipe()
	as_reader(r)
	as_closer(r)
	as_read_closer(r)
	as_writer(w)
	as_closer(w)
	as_write_closer(w)
}

fn test_simple_implementations_conformance() {
	mut b := strings.new_builder(4)
	as_writer(b)
	as_writer(io.Discard{})
	as_reader(io.LimitedReader{})
	as_reader(io.TeeReader{})
	as_reader(io.MultiReader{})
	as_reader(io.SectionReader{})
	mut rw := io.make_readerwriter(io.new_string_reader(''), io.discard)
	as_reader(rw)
	as_writer(rw)
	as_reader_writer(rw)
}

fn test_fs_conformance() {
	mut mem := fs.new_mem_fs()
	as_fs_fs(mem)
	mut file := mem.create('conformance.txt')! as fs.MemFile
	as_fs_file(file)
	as_fs_read_dir_file(file)
	as_reader(file)
	as_writer(file)
	as_seeker(file)
	as_closer(file)
	as_flusher(file)
	as_peeker(file)
	as_byte_reader(file)
	as_sized(file)
	as_random_reader(file)
	as_random_writer(file)
	as_reader_writer(file)
	as_read_closer(file)
	as_write_closer(file)
	as_read_write_closer(file)
	as_read_write_seeker(file)
	as_read_write_seek_closer(file)
	as_random_read_writer(file)
	mut os_file := fs.os_file(os.File{})
	as_fs_file(os_file)
	as_fs_read_dir_file(os_file)
	as_reader(os_file)
	as_seeker(os_file)
	as_closer(os_file)
	as_read_closer(os_file)
}

struct ShortWriter {
mut:
	written []u8
	max     int
}

fn (mut w ShortWriter) write(buf []u8) !int {
	n := if buf.len < w.max { buf.len } else { w.max }
	w.written << buf[..n]
	return n
}

struct BadCountWriter {
mut:
	count int
}

fn (mut w BadCountWriter) write(_ []u8) !int {
	return w.count
}

struct FailingWriter {
	msg string
}

fn (mut w FailingWriter) write(_ []u8) !int {
	return error(w.msg)
}

struct FailingReader {
	msg string
}

fn (mut r FailingReader) read(mut _ []u8) !int {
	return error(r.msg)
}

struct BadCountReader {
	count int
}

fn (mut r BadCountReader) read(mut _ []u8) !int {
	return r.count
}

fn test_write_all_retries_short_writes() {
	mut w := &ShortWriter{ max: 2 }
	input := 'abcdefghij'.bytes()
	io.write_all(mut w, input)!
	assert w.written == input
}

fn test_write_all_empty_buffer() {
	mut w := &ShortWriter{ max: 2 }
	io.write_all(mut w, []u8{})!
	assert w.written.len == 0
}

fn test_write_all_rejects_invalid_counts() {
	for count in [-1, 0, 5] {
		mut w := &BadCountWriter{ count: count }
		if _ := io.write_all(mut w, 'abc'.bytes()) {
			assert false, 'expected an error for write count ${count}'
		}
	}
}

fn test_write_all_propagates_writer_error() {
	mut w := &FailingWriter{ msg: 'write failed' }
	if _ := io.write_all(mut w, 'abc'.bytes()) {
		assert false
	} else {
		assert err.msg() == 'write failed'
	}
}

fn test_write_byte() {
	mut w := &ShortWriter{ max: 1 }
	io.write_byte(mut w, `X`)!
	assert w.written == [`X`]
	mut bad := &BadCountWriter{ count: 0 }
	if _ := io.write_byte(mut bad, `X`) {
		assert false
	}
}

fn test_read_all_propagates_non_eof_errors() {
	mut r := &FailingReader{ msg: 'read failed' }
	if _ := io.read_all(reader: r) {
		assert false
	} else {
		assert err.msg() == 'read failed'
	}
}

fn test_read_all_rejects_invalid_counts() {
	for count in [-1, 11] {
		mut r := &BadCountReader{ count: count }
		if _ := io.read_all(reader: r) {
			assert false, 'expected an error for read count ${count}'
		}
	}
}

fn test_cp_with_nonpositive_buffer_size() {
	mut src := io.new_string_reader('hello')
	mut dst := bytes.new_buffer()
	io.cp(mut src, mut dst, buffer_size: 0)!
	assert dst.str() == 'hello'
}

fn test_helpers_accept_os_file_legacy_eof() {
	path := os.join_path(os.temp_dir(), 'v_io_legacy_eof_test.txt')
	os.write_file(path, 'legacy eof data')!
	defer {
		os.rm(path) or {}
	}
	mut f := os.open_file(path, 'r')!
	defer {
		f.close()
	}
	assert io.read_all(reader: f, read_to_end_of_stream: true)! == 'legacy eof data'.bytes()
	mut f2 := os.open_file(path, 'r')!
	defer {
		f2.close()
	}
	mut out := bytes.new_buffer()
	assert io.copy(mut out, mut f2)! == 15
	assert out.str() == 'legacy eof data'
}
