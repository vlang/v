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
#include <sys/mman.h>
#include <unistd.h>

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

int main(void) {
	void* stack = v_thread_signal_stack_enter(NULL, 0);
	assert(stack != NULL);
	v_thread_signal_stack_leave(stack);
	stack_t current;
	assert(sigaltstack(NULL, &current) == 0);
	assert(current.ss_flags & SS_DISABLE);
	unsigned char vec;
	errno = 0;
	assert(mincore(stack, (size_t)sysconf(_SC_PAGESIZE), (void*)&vec) == -1);
	assert(errno == ENOMEM);
	return 0;
}
')!
	compile := os.exec([compiler, '-pthread', '-I', os.join_path(@VEXEROOT, 'vlib', 'builtin'),
		source, '-o', binary])
	assert compile.exit_code == 0, compile.output
	res := os.exec([binary])
	assert res.exit_code == 0, res.output
}
