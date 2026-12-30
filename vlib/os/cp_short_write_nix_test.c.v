module os

#include <sys/resource.h>

struct C.rlimit {
mut:
	rlim_cur u64
	rlim_max u64
}

fn C.getrlimit(resource i32, limit &C.rlimit) i32
fn C.setrlimit(resource i32, limit &C.rlimit) i32

// A write that fills the file size limit writes fewer bytes than asked for. cp must
// write the rest instead of treating a short write as a complete one, and report the
// failure when the next write hits the limit.
fn test_cp_reports_a_short_write() {
	dir := join_path(vtmp_dir(), 'cp_short_write_${getpid()}')
	mkdir_all(dir) or { panic('${err}') }
	defer {
		rmdir_all(dir) or {}
	}
	src := join_path(dir, 'src.txt')
	dst := join_path(dir, 'dst.txt')
	write_file(src, '0123456789abcdefghij')!
	mut limit := C.rlimit{}
	assert C.getrlimit(C.RLIMIT_FSIZE, &limit) == 0
	saved_limit := limit
	limit.rlim_cur = 10
	previous := signal_opt(.xfsz, ignore_signal_handler) or { panic('${err}') }
	defer {
		signal_opt(.xfsz, previous) or {}
		C.setrlimit(C.RLIMIT_FSIZE, &saved_limit)
	}
	assert C.setrlimit(C.RLIMIT_FSIZE, &limit) == 0
	cp(src, dst) or {
		assert err.msg() == 'cp: failed to write to ${dst}', err.msg()
		return
	}
	assert false, 'cp reported success for an incomplete copy'
}
