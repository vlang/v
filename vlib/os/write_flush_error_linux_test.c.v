import os

#include <sys/resource.h>
#include <signal.h>

struct C.rlimit {
mut:
	rlim_cur u64
	rlim_max u64
}

fn C.getrlimit(resource i32, limit &C.rlimit) i32
fn C.setrlimit(resource i32, limit &C.rlimit) i32

// A short write to /dev/full stays in the stdio buffer, so the error only
// surfaces when the stream is flushed. write_file, write_bytes, write_lines
// and write_file_array must report it instead of discarding it in close().
// See https://github.com/vlang/v/issues/37832
fn test_write_functions_report_errors_when_the_flush_fails() {
	$if linux {
		mut failed := 0
		os.write_file('/dev/full', 'hello') or { failed++ }
		os.write_bytes('/dev/full', 'hello'.bytes()) or { failed++ }
		os.write_lines('/dev/full', ['hello']) or { failed++ }
		os.write_file_array('/dev/full', 'hello'.bytes()) or { failed++ }
		assert failed == 4, 'expected all four writes to /dev/full to fail, ${failed} did'
		// A failed write must not unlink the device it was aimed at.
		assert os.exists('/dev/full')
	} $else {
		assert true
	}
}

// With RLIMIT_FSIZE at zero, even a short buffered write fails at the flush.
// The caller must see the error, and the partial file must be removed.
// See https://github.com/vlang/v/issues/37832
fn test_write_file_removes_partial_file_when_flush_fails() {
	$if linux {
		path := os.join_path(os.vtmp_dir(), 'write_flush_${os.getpid()}.txt')
		os.rm(path) or {}
		defer { os.rm(path) or {} }
		mut limit := C.rlimit{}
		assert C.getrlimit(C.RLIMIT_FSIZE, &limit) == 0
		saved := limit
		previous := unsafe { C.signal(C.SIGXFSZ, voidptr(C.SIG_IGN)) }
		assert previous != unsafe { voidptr(-1) }
		defer {
			unsafe { C.signal(C.SIGXFSZ, previous) }
			C.setrlimit(C.RLIMIT_FSIZE, &saved)
		}
		limit.rlim_cur = 0
		assert C.setrlimit(C.RLIMIT_FSIZE, &limit) == 0
		mut failed := false
		os.write_file(path, 'hello') or { failed = true }
		assert failed, 'write_file to a zero-size-limited file must fail'
		assert !os.exists(path), 'a failed write_file must remove the partial file'
	} $else {
		assert true
	}
}
