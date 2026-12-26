// Freestanding process syscall, child lifetime and cleanup regressions.
//
// Split from freestanding_process_and_macos_libc_abi_test.v (issue #34350):
// v test allows one test program 300 s, so the runtime matrix is grouped by
// theme into separate programs that run in parallel.
import os

fn test_freestanding_process_syscalls_and_child_lifetimes() ! {
	$if !((linux && (amd64 || arm64)) || (macos && amd64)) {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'freestanding_process_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	fixture := os.join_path(@VEXEROOT, 'vlib/os/testdata/freestanding_process')
	modes := ['hosted', 'syscalls', 'syscalls_autofree', 'instrumented']
	for optimized in [false, true] {
		binaries := modes.map(os.join_path(root, '${it}_${optimized}'))
		mut jobs := []thread os.Result{}
		for i, mode in modes {
			mut command := [@VEXE, '-no-retry-compilation', '-gc', 'none', '-cc', 'clang']
			if optimized { command << '-prod' }
			if mode == 'syscalls_autofree' { command << '-autofree' }
			if mode != 'hosted' { command << '-syscalls' }
			if mode == 'instrumented' {
				// Instrumentation must not add a callback between fork and exec,
				// including in the string tests and syscall leaf wrappers.
				command << ['-trace-calls', '-profile', os.join_path(root, 'profile_${optimized}.txt')]
			} else {
				command << ['-d', 'process_test_hooks', '-cflags', '-DPROCESS_TEST_HOOKS']
			}
			$if linux {
				if mode != 'hosted' {
					command << ['-d', 'process_track_alloc', '-cflags', '-DPROCESS_TRACK_ALLOC',
						'-ldflags', '-Wl,--wrap=malloc,--wrap=calloc,--wrap=realloc,--wrap=free']
				}
			}
			source := os.join_path(fixture, if mode == 'instrumented' {
				'instrumented.c.v'
			} else {
				'main.v'
			})
			command << ['-o', binaries[i], source]
			jobs << spawn os.exec(command)
		}
		for i, built in jobs.wait() {
			mode := modes[i]
			assert built.exit_code == 0, '${mode}/${optimized}: ${built.output}'
			if mode == 'instrumented' {
				ran := os.exec([binaries[i]])
				assert ran.exit_code == 0 && ran.output.contains('instrumented Process passed'), ran.output
				continue
			}
			// Keep a sparse inherited descriptor open, as a test runner can.
			ran := os.exec(['sh', '-c', 'exec "\$1" 9</dev/null', 'sh', binaries[i]])
			assert ran.exit_code == 0, '${mode}/${optimized}: ${ran.output}'
			assert ran.output.trim_space() == 'freestanding Process passed', ran.output
		}
	}
}
