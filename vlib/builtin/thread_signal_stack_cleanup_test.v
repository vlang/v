import os

fn test_thread_signal_stack_cleanup() ! {
	$if !(linux || macos) {
		return
	}
	compiler := os.find_abs_path_of_executable('clang') or {
		os.find_abs_path_of_executable('gcc') or { return error('Clang or GCC required') }
	}
	work_dir := os.join_path(os.vtmp_dir(), 'thread_signal_stack_cleanup_${os.getpid()}')
	os.mkdir_all(work_dir)!
	defer {
		os.rmdir_all(work_dir) or {}
	}
	source := os.join_path(work_dir, 'cleanup.c')
	binary := os.join_path(work_dir, 'cleanup')
	os.write_file(source, r'
#include <assert.h>
#include <errno.h>
#include <signal.h>
#include <stddef.h>
#include <sys/mman.h>

// Check the exact mapping released. Darwin can report success from mincore
// even for an unmapped range.
static void* registered_base;
static size_t registered_size;
static int release_count;
static int checked_munmap(void* base, size_t size) {
	assert(base == registered_base);
	assert(size == registered_size);
	int rc = munmap(base, size);
	assert(rc == 0);
	release_count++;
	return rc;
}
#define munmap checked_munmap

// Exercise the real Darwin syscall on macOS, and its stricter disable request on Linux.
#if defined(__linux__)
static int checked_sigaltstack(const stack_t* ss, stack_t* old) {
	if (ss != NULL && (ss->ss_flags & SS_DISABLE) && ss->ss_size == 0) {
		errno = ENOMEM;
		return -1;
	}
	return sigaltstack(ss, old);
}
#define sigaltstack checked_sigaltstack
#endif
#include "segfault_handler_nix.c"
#undef sigaltstack
#undef munmap

int main(void) {
	void* stack = v_thread_signal_stack_enter(NULL, 0);
	assert(stack != NULL);
	stack_t registered;
	assert(sigaltstack(NULL, &registered) == 0);
	assert(!(registered.ss_flags & SS_DISABLE));
	assert(registered.ss_sp == stack);
	registered_base = registered.ss_sp;
	registered_size = registered.ss_size;
	v_thread_signal_stack_leave(stack);
	stack_t current;
	assert(sigaltstack(NULL, &current) == 0);
	assert(current.ss_flags & SS_DISABLE);
	assert(release_count == 1);
	return 0;
}
')!
	compile := os.exec([compiler, '-pthread', '-I', os.join_path(@VEXEROOT, 'vlib', 'builtin'),
		source, '-o', binary])
	assert compile.exit_code == 0, compile.output
	res := os.exec([binary])
	assert res.exit_code == 0, res.output
}
