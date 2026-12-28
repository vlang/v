// Freestanding bare process regressions (no libc, with and without autofree).
//
// Split from freestanding_process_and_macos_libc_abi_test.v (issue #34350):
// v test allows one test program 300 s, so the runtime matrix is grouped by
// theme into separate programs that run in parallel.
import os

fn test_freestanding_bare_process_syscalls_and_child_lifetimes() ! {
	$if !((linux && (amd64 || arm64)) || (macos && amd64)) {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'freestanding_bare_process_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(@VEXEROOT, 'vlib/os/testdata/freestanding_process/main.v')
	modes := ['bare', 'autofree']
	for optimized in [false, true] {
		binaries := modes.map(os.join_path(root, '${it}_${optimized}'))
		mut jobs := []thread os.Result{}
		for i, mode in modes {
			mut command := [@VEXE, '-no-retry-compilation', '-gc', 'none', '-cc', 'clang']
			if optimized { command << '-prod' }
			command << '-freestanding'
			if mode == 'autofree' { command << '-autofree' }
			command << ['-o', binaries[i], source]
			jobs << spawn os.exec(command)
		}
		for i, built in jobs.wait() {
			mode := modes[i]
			assert built.exit_code == 0, '${mode}/${optimized}: ${built.output}'
			// Keep a sparse inherited descriptor open, as a test runner can.
			ran := os.exec(['sh', '-c', 'exec "\$1" 9</dev/null', 'sh', binaries[i]])
			assert ran.exit_code == 0, '${mode}/${optimized}: ${ran.output}'
			assert ran.output.trim_space() == 'freestanding Process passed', ran.output
		}
	}
}
