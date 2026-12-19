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

// Code that reads until `os.Eof` would take a failed read reported as `os.Eof` for a whole file.
fn test_a_failed_read_is_not_reported_as_the_end_of_the_file() {
	path := os.join_path(contents_root, 'write_only.txt')
	mut f := os.create(path) or {
		assert false, 'create: ${err}'
		return
	}
	defer { f.close() }
	mut buf := []u8{len: 8}
	n := f.read(mut buf) or {
		assert err is os.NotExpected, 'read of a write-only file: ${err.type_name()}: ${err}'
		$if freestanding || syscalls {
			assert err.code() == 9 // EBADF
			assert err.msg().starts_with('unexpected error from read: ')
		} $else {
			assert err.code() == -1
			assert err.msg() == 'unexpected error from fread'
		}
		return
	}
	assert false, 'read of a write-only file returned ${n}'
}

fn test_read_into_an_empty_buffer_returns_eof_and_consumes_nothing() {
	path := os.join_path(contents_root, 'empty_read.txt')
	os.write_file(path, 'abc') or {
		assert false, 'write_file: ${err}'
		return
	}
	mut f := os.open(path) or {
		assert false, 'open: ${err}'
		return
	}
	defer { f.close() }
	mut empty := []u8{}
	mut is_eof := false
	n := f.read(mut empty) or {
		is_eof = err is os.Eof
		-1
	}
	assert is_eof, 'read into an empty buffer returned ${n}'
	mut buf := []u8{len: 8}
	count := f.read(mut buf) or { -1 }
	assert count == 3
	assert buf[..count].bytestr() == 'abc'
}

fn test_write_of_an_empty_buffer_succeeds_and_returns_zero() {
	path := os.join_path(contents_root, 'empty_write.txt')
	mut f := os.create(path) or {
		assert false, 'create: ${err}'
		return
	}
	defer { f.close() }
	n := f.write([]u8{}) or {
		assert false, 'write of an empty buffer: ${err}'
		return
	}
	assert n == 0
}

// `is_opened` is a public field, so a caller can clear it while the file still has its handle.
fn test_read_and_write_refuse_a_file_marked_as_not_opened() {
	path := os.join_path(contents_root, 'marked.txt')
	mut f := os.create(path) or {
		assert false, 'create: ${err}'
		return
	}
	f.is_opened = false
	write_error := write_error_of(mut f, 'abc'.bytes())
	empty_write_error := write_error_of(mut f, []u8{})
	f.is_opened = true
	f.close()
	assert write_error == 'os: file not opened'
	assert empty_write_error == 'os: file not opened'
	assert os.file_size(path) == 0

	os.write_file(path, 'abc') or {
		assert false, 'write_file: ${err}'
		return
	}
	mut r := os.open(path) or {
		assert false, 'open: ${err}'
		return
	}
	r.is_opened = false
	read_error := read_error_of(r, 8)
	empty_read_error := read_error_of(r, 0)
	r.is_opened = true
	r.close()
	assert read_error == 'os: file not opened'
	assert empty_read_error == 'os: file not opened'
}

// In `-freestanding` and `-syscalls` builds a file has no C handle, so this `File` is stdin there.
fn test_read_and_write_refuse_a_file_without_a_handle() {
	$if !freestanding && !syscalls {
		mut f := os.File{
			is_opened: true
		}
		assert read_error_of(f, 8) == 'os: file not opened'
		assert write_error_of(mut f, 'abc'.bytes()) == 'os: file not opened'
	}
}

// read_error_of returns the message of the error that a read of `size` bytes from `f` fails with.
fn read_error_of(f os.File, size int) string {
	mut buf := []u8{len: size}
	n := f.read(mut buf) or { return err.msg() }
	return 'no error, ${n} bytes read'
}

// write_error_of returns the message of the error that writing `data` to `f` fails with.
fn write_error_of(mut f os.File, data []u8) string {
	n := f.write(data) or { return err.msg() }
	return 'no error, ${n} bytes written'
}
