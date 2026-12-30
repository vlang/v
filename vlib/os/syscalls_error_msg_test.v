// In `-freestanding` and `-syscalls` builds the os functions take their error
// reason from the in-module errno table (see the README), so each message ends
// in that reason, not in a bare errno number. Default builds only check that the
// same calls fail. Run the `-syscalls` rows with `v -syscalls run <this file>`.
import os

const tfolder = os.join_path(os.vtmp_dir(), 'syscalls_error_msg_test_${os.getpid()}')

const enoent = 2
const ebadf = 9
const enotdir = 20
const eisdir = 21
const einval = 22
const enospc = 28

fn testsuite_begin() {
	os.rmdir_all(tfolder) or {}
	os.mkdir_all(tfolder) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(tfolder) or {}
}

// check_reason asserts that, in builds that use the errno table, `err` keeps the
// errno `want` in its code and ends in that errno's reason text.
fn check_reason(err IError, want int, what string) {
	$if freestanding || syscalls {
		msg := err.msg()
		if !msg.ends_with(': ' + os.posix_get_error_msg(want)) || err.code() != want {
			eprintln('row ${what}: code ${err.code()}, msg ${msg}')
		}
		assert err.code() == want, '${what}: code ${err.code()}, msg ${msg}'
		assert msg.ends_with(': ' + os.posix_get_error_msg(want)), '${what}: ${msg}'
		assert !msg.contains('errno '), '${what}: ${msg}'
	}
}

fn test_open_file_on_a_missing_folder() {
	path := os.join_path(tfolder, 'open_file_missing_dir', 'f.txt')
	os.open_file(path, 'w') or {
		check_reason(err, enoent, 'open_file')
		return
	}
	assert false, 'open_file in a missing folder succeeded'
}

fn test_open_on_a_missing_file() {
	path := os.join_path(tfolder, 'open_missing.txt')
	os.open(path) or {
		check_reason(err, enoent, 'open')
		return
	}
	assert false, 'open of a missing file succeeded'
}

fn test_create_in_a_missing_folder() {
	path := os.join_path(tfolder, 'create_missing_dir', 'f.txt')
	os.create(path) or {
		check_reason(err, enoent, 'create')
		return
	}
	assert false, 'create in a missing folder succeeded'
}

fn test_read_from_a_write_only_file() {
	path := os.join_path(tfolder, 'read_write_only.txt')
	mut f := os.create(path) or { panic(err) }
	defer {
		f.close()
	}
	mut buf := []u8{len: 8}
	f.read(mut buf) or {
		check_reason(err, ebadf, 'File.read')
		return
	}
	assert false, 'read from a write-only file succeeded'
}

fn test_read_file_on_a_missing_file() {
	path := os.join_path(tfolder, 'read_file_missing.txt')
	os.read_file(path) or {
		check_reason(err, enoent, 'read_file open')
		return
	}
	assert false, 'read_file of a missing file succeeded'
}

fn test_read_file_on_a_folder() {
	path := os.join_path(tfolder, 'read_file_dir')
	os.mkdir(path) or { panic(err) }
	os.read_file(path) or {
		check_reason(err, eisdir, 'read_file read')
		return
	}
	assert false, 'read_file of a folder succeeded'
}

fn test_write_file_on_a_folder() {
	path := os.join_path(tfolder, 'write_file_dir')
	os.mkdir(path) or { panic(err) }
	os.write_file(path, 'x') or {
		check_reason(err, eisdir, 'write_file open')
		return
	}
	assert false, 'write_file over a folder succeeded'
}

fn check_full_device_write(err IError, what string) {
	$if freestanding || syscalls {
		check_reason(err, enospc, what)
	} $else $if vlibc ? {
		// Hosted vlibc reports the errno name instead of the libc description.
		assert err.code() == enospc, '${what}: ${err.msg()}'
	} $else {
		assert err.msg().contains(os.posix_get_error_msg(enospc))
	}
}

// Small writes can succeed in the stdio buffer and fail only when the stream is closed.
fn test_write_file_on_a_full_device() {
	$if linux {
		os.write_file('/dev/full', 'x') or {
			check_full_device_write(err, 'write_file write')
			return
		}
		assert false, 'write_file to /dev/full succeeded'
	}
}

fn test_write_bytes_on_a_full_device() {
	$if linux {
		os.write_bytes('/dev/full', 'hello'.bytes()) or {
			check_full_device_write(err, 'write_bytes write')
			return
		}
		assert false, 'write_bytes to /dev/full succeeded'
	}
}

fn test_write_lines_on_a_full_device() {
	$if linux {
		os.write_lines('/dev/full', ['hello']) or {
			assert err.msg().contains(os.posix_get_error_msg(enospc))
			return
		}
		assert false, 'write_lines to /dev/full succeeded'
	}
}

fn test_ls_on_a_file() {
	path := os.join_path(tfolder, 'ls_file.txt')
	os.write_file(path, 'x') or { panic(err) }
	// Linux refuses the open with ENOTDIR; on macOS the open succeeds and the
	// directory read fails with EINVAL, so this row reaches the readdir error there.
	want := $if macos { einval } $else { enotdir }
	os.ls(path) or {
		check_reason(err, want, 'ls')
		return
	}
	assert false, 'ls of a file succeeded'
}
