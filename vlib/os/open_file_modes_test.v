// These tests report a failed call through an assert, never through `!` or `panic`: a test that
// returns an error stops the whole test program, and the report then names no test. They live
// apart from file_test.v, where such a test runs before them.
import os

const tfolder = os.join_path(os.vtmp_dir(), 'os_open_file_modes_${os.getpid()}')

fn testsuite_begin() {
	os.rmdir_all(tfolder) or {}
	os.mkdir_all(tfolder) or { assert false, 'mkdir_all(${tfolder}): ${err}' }
}

fn testsuite_end() {
	os.rmdir_all(tfolder) or {}
}

fn test_open_file_w_plus_creates_a_file_and_reads_back_what_it_wrote() {
	path := os.join_path_single(tfolder, 'w_plus_new')
	os.rm(path) or {}
	mut f := os.open_file(path, 'w+') or {
		assert false, 'open_file(`w+`) on a missing file: ${err}'
		return
	}
	f.write_string('read back') or {
		f.close()
		assert false, 'write: ${err}'
		return
	}
	f.flush()
	f.seek(0, .start) or {
		f.close()
		assert false, 'seek: ${err}'
		return
	}
	mut buf := []u8{len: 9}
	n := f.read(mut buf) or { -1 }
	f.close()
	assert n == 9
	assert buf.bytestr() == 'read back'
}

fn test_open_file_wx_creates_a_missing_file() {
	path := os.join_path_single(tfolder, 'wx_missing')
	os.rm(path) or {}
	mut f := os.open_file(path, 'wx') or {
		assert false, 'open_file(`wx`) on a missing file: ${err}'
		return
	}
	f.close()
	assert os.is_file(path)
}

fn test_open_file_default_permission_lets_the_file_be_opened_for_writing_again() {
	path := os.join_path_single(tfolder, 'default_permission')
	os.rm(path) or {}
	mut first := os.open_file(path, 'w') or {
		assert false, 'first open_file(`w`): ${err}'
		return
	}
	first.write_string('one') or { assert false, 'first write: ${err}' }
	first.close()
	mut second := os.open_file(path, 'w') or {
		assert false, 'the file open_file created with the default permission cannot be opened for writing again: ${err}'
		return
	}
	second.write_string('two') or { assert false, 'second write: ${err}' }
	second.close()
	assert os.read_file(path) or { '' } == 'two'
}

fn test_open_file_sets_the_fd_of_the_file() {
	path := os.join_path_single(tfolder, 'written_through_fd')
	os.rm(path) or {}
	mut f := os.open_file(path, 'w') or {
		assert false, 'open_file(`w`): ${err}'
		return
	}
	fd := f.fd
	// 0, 1 and 2 are the standard streams, so a file opened here has a higher descriptor.
	assert fd > 2, 'File.fd is ${fd}'
	if fd > 2 {
		os.fd_write(fd, 'through fd')
	}
	f.close()
	assert os.read_file(path) or { '' } == 'through fd'
}

fn test_open_file_and_reopen_turn_forward_slashes_into_backslashes() {
	$if !windows {
		return
	}
	// After the `\\?\` prefix Windows takes `/` as part of a name, not as a separator,
	// so open_file and reopen must replace it themselves.
	plain := os.join_path_single(tfolder, 'after_long_prefix.txt')
	prefixed := '\\\\?\\' + os.real_path(tfolder) + '/after_long_prefix.txt'
	os.rm(plain) or {}
	mut f := os.open_file(prefixed, 'w') or {
		assert false, 'open_file(${prefixed}): ${err}'
		return
	}
	f.write_string('prefixed') or { assert false, 'write: ${err}' }
	f.close()
	assert os.read_file(plain) or { '' } == 'prefixed'
	other := os.join_path_single(tfolder, 'other.txt')
	os.write_file(other, 'other') or {
		assert false, 'write_file: ${err}'
		return
	}
	mut g := os.open(other) or {
		assert false, 'open: ${err}'
		return
	}
	g.reopen(prefixed, 'r') or {
		g.close()
		assert false, 'reopen(${prefixed}): ${err}'
		return
	}
	mut buf := []u8{len: 8}
	n := g.read(mut buf) or { -1 }
	g.close()
	assert n == 8
	assert buf.bytestr() == 'prefixed'
}

// `-freestanding` sets `freestanding` without `syscalls`. On macOS `-syscalls` sets `syscalls`
// without `freestanding`. Each build must open, write and read a file, and reopen must report
// that it is not implemented, which shows it took its freestanding branch.
fn test_open_file_and_reopen_in_freestanding_and_syscalls_builds() {
	$if !((linux && (amd64 || arm64)) || macos) {
		return
	}
	source := os.join_path(@VEXEROOT, 'vlib/os/testdata/freestanding_open_file/open_reopen.v')
	for flag in ['-freestanding', '-syscalls'] {
		binary := os.join_path(tfolder, 'open_reopen${flag}')
		built := os.exec([@VEXE, '-no-retry-compilation', '-cc', 'cc', flag, '-o', binary, source])
		assert built.exit_code == 0, '${flag}: ${built.output}'
		ran := os.exec([binary, os.join_path(tfolder, 'data${flag}.txt')])
		assert ran.exit_code == 0, '${flag}: ${ran.output}'
		assert ran.output.contains('open=ok'), '${flag}: ${ran.output}'
		assert ran.output.contains('read=hello-fs'), '${flag}: ${ran.output}'
		assert ran.output.contains('reopen=err:File.reopen() is not implemented in freestanding builds'), '${flag}: ${ran.output}'
	}
}
