import os

const contents_root = os.join_path(os.vtmp_dir(), 'os_file_contents_${os.getpid()}')

fn testsuite_begin() {
	os.rmdir_all(contents_root) or {}
	os.mkdir(contents_root)!
}

fn testsuite_end() {
	os.rmdir_all(contents_root) or {}
}

fn test_truncate_preserves_contents_and_zero_fills_extension() ! {
	path := os.join_path(contents_root, 'contents.txt')
	os.write_file(path, 'hello world')!

	os.truncate(path, 11)!
	assert os.read_file(path)! == 'hello world'

	os.truncate(path, 5)!
	assert os.read_file(path)! == 'hello'

	os.truncate(path, 8)!
	assert os.read_bytes(path)! == [u8(`h`), `e`, `l`, `l`, `o`, 0, 0, 0]

	os.truncate(path, 0)!
	assert os.file_size(path) == 0
	assert os.read_bytes(path)!.len == 0
}

fn test_truncate_missing_file_returns_error_without_creating_it() ! {
	path := os.join_path(contents_root, 'missing.txt')
	os.truncate(path, 5) or {
		assert !os.exists(path)
		return
	}
	assert false, 'truncate of a missing file must fail'
}

fn test_write_file_array_closes_file_on_write_error() {
	// a failed write must not leak the file descriptor: close() used to run
	// after the fallible write, so every ENOSPC left a descriptor behind.
	// Writing several megabytes to /dev/full forces the failure while the
	// descriptor is still open.
	// See https://github.com/vlang/v/issues/30154
	$if linux {
		block := []u8{len: 4096, init: 0x41}
		arr := block.repeat(1024)
		before := os.ls('/proc/self/fd')!.len
		mut failed := 0
		for _ in 0 .. 10 {
			os.write_file_array('/dev/full', arr) or { failed++ }
		}
		assert failed == 10
		after := os.ls('/proc/self/fd')!.len
		assert after == before
	} $else {
		assert true
	}
}

fn test_write_file_array_handles_success_and_empty_buffer() {
	path := os.join_path(contents_root, 'array.bin')
	data := [u8(0), 0x41, 0xff]
	os.write_file_array(path, data)!
	assert os.read_bytes(path)! == data
	os.write_file_array(path, []u8{})!
	assert os.read_bytes(path)!.len == 0
}
