// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module os

const positioned_io_root = join_path_single(vtmp_dir(), 'os_positioned_io_${getpid()}')

fn testsuite_begin() {
	rmdir_all(positioned_io_root) or {}
	mkdir_all(positioned_io_root)!
}

fn testsuite_end() {
	rmdir_all(positioned_io_root) or {}
}

fn test_write_to_overwrites_at_position_and_leaves_the_cursor_at_the_end() {
	path := join_path(positioned_io_root, 'write_to.txt')
	mut f := create(path)!
	f.write_string('0123456789')!
	assert f.write_to(2, 'ab'.bytes())! == 2
	// The cursor is reset to the end of the file, so a later write appends.
	assert f.write_string('!')! == 1
	f.close()
	assert read_file(path)! == '01ab456789!'
}

fn test_read_from_reads_at_position() {
	path := join_path(positioned_io_root, 'read_from.txt')
	write_file(path, '0123456789')!
	mut f := open(path)!
	defer {
		f.close()
	}
	mut buf := []u8{len: 4}
	assert f.read_from(2, mut buf)! == 4
	assert buf.bytestr() == '2345'
	// An empty buffer reads nothing, and does not touch the file.
	mut empty := []u8{}
	assert f.read_from(0, mut empty)! == 0
}

fn test_write_ptr_at_and_read_into_ptr() {
	path := join_path(positioned_io_root, 'ptr_at.txt')
	mut f := create(path)!
	f.write_string('hello world')!
	payload := 'ABC'.bytes()
	unsafe {
		assert f.write_ptr_at(payload.data, payload.len, 6) == 3
	}
	f.close()
	assert read_file(path)! == 'hello ABCld'
	mut r := open(path)!
	defer {
		r.close()
	}
	mut buf := []u8{len: 3}
	unsafe {
		assert r.read_into_ptr(buf.data, 3)! == 3
	}
	assert buf.bytestr() == 'hel'
}

fn test_read_bytes_at_past_eof_returns_an_empty_array() {
	path := join_path(positioned_io_root, 'read_bytes_at.txt')
	write_file(path, 'abcdef')!
	mut f := open(path)!
	defer {
		f.close()
	}
	assert f.read_bytes_at(3, 2).bytestr() == 'cde'
	// Reading past the end fails inside read_bytes_into, which returns no bytes.
	assert f.read_bytes_at(3, u64(1_000_000)) == []
}

fn test_flush_on_a_closed_file_does_nothing() {
	path := join_path(positioned_io_root, 'flush_closed.txt')
	mut f := create(path)!
	f.close()
	assert !f.is_opened
	f.flush() // must not crash on a closed file
}

fn test_reading_a_closed_file_reports_that_it_is_not_opened() {
	mut f := File{}
	mut buf := []u8{len: 1}
	f.read(mut buf) or {
		assert err.msg() == 'os: file not opened'
		return
	}
	assert false, 'reading a closed file must fail'
}

fn test_reading_a_write_only_file_reports_an_unexpected_error() {
	path := join_path(positioned_io_root, 'write_only.txt')
	mut f := open_file(path, 'w')!
	defer {
		f.close()
	}
	mut buf := []u8{len: 1}
	f.read(mut buf) or {
		assert err.msg() == 'unexpected error from fread'
		assert err.code() == -1
		return
	}
	assert false, 'reading a write only file must fail'
}

struct ZeroSizedMarker {}

fn test_read_struct_of_a_zero_sized_type_fails() {
	path := join_path(positioned_io_root, 'zero_sized.bin')
	mut f := create(path)!
	defer {
		f.close()
	}
	mut marker := ZeroSizedMarker{}
	assert sizeof(ZeroSizedMarker) == 0
	f.read_struct(mut marker) or {
		assert err.msg() == 'os: size of type is 0'
		return
	}
	assert false, 'reading a zero sized type must fail'
}

fn test_stderr_names_descriptor_two() {
	f := stderr()
	assert f.fd == 2
	assert f.is_opened
}
