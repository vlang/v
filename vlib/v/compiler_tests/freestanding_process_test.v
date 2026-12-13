import os
import time
import v.cmdexec

fn test_freestanding_process_syscalls_and_child_lifetimes() ! {
	$if !((linux && (amd64 || arm64)) || (macos && amd64)) {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'freestanding_process_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(@VEXEROOT, 'vlib/os/testdata/freestanding_process/main.v')
	for optimized in [false, true] {
		for mode in ['hosted', 'syscalls', 'syscalls_autofree', 'bare', 'autofree'] {
			binary := os.join_path(root, '${mode}_${optimized}')
			mut command := [@VEXE, '-no-retry-compilation', '-gc', 'none', '-cc', 'clang']
			if optimized { command << '-prod' }
			if mode in ['bare', 'autofree'] { command << '-freestanding' }
			if mode in ['autofree', 'syscalls_autofree'] { command << '-autofree' }
			if mode in ['syscalls', 'syscalls_autofree'] { command << '-syscalls' }
			if mode in ['hosted', 'syscalls', 'syscalls_autofree'] {
				command << ['-d', 'process_test_hooks', '-cflags', '-DPROCESS_TEST_HOOKS']
				$if linux {
					if mode != 'hosted' {
						command << ['-d', 'process_track_alloc', '-cflags', '-DPROCESS_TRACK_ALLOC',
							'-ldflags', '-Wl,--wrap=malloc,--wrap=calloc,--wrap=realloc,--wrap=free']
					}
				}
			}
			command << ['-o', binary, source]
			built := os.exec(command)
			assert built.exit_code == 0, '${mode}/${optimized}: ${built.output}'
			// Keep a sparse inherited descriptor open, as a test runner can.
			ran := os.exec(['sh', '-c', 'exec "\$1" 9</dev/null', 'sh', binary])
			assert ran.exit_code == 0, '${mode}/${optimized}: ${ran.output}'
			assert ran.output.trim_space() == 'freestanding Process passed', ran.output
		}
		// Instrumentation must not add a runtime callback anywhere between fork
		// and exec, including the string tests and syscall leaf wrappers.
		binary := os.join_path(root, 'instrumented_${optimized}')
		mut instrumented := [@VEXE, '-no-retry-compilation', '-gc', 'none', '-cc', 'clang', '-syscalls',
			'-trace-calls', '-profile', os.join_path(root, 'profile_${optimized}.txt')]
		if optimized { instrumented << '-prod' }
		$if linux {
			instrumented << ['-d', 'process_track_alloc', '-cflags', '-DPROCESS_TRACK_ALLOC', '-ldflags',
				'-Wl,--wrap=malloc,--wrap=calloc,--wrap=realloc,--wrap=free']
		}
		instrumented << ['-o', binary,
			os.join_path(@VEXEROOT, 'vlib/os/testdata/freestanding_process/instrumented.c.v')]
		built := os.exec(instrumented)
		assert built.exit_code == 0, built.output
		ran := os.exec([binary])
		assert ran.exit_code == 0 && ran.output.contains('instrumented Process passed'), ran.output
	}
}

fn test_vfork_session_descriptor_duplication_exec_and_parent_stack() ! {
	$if !linux || (!amd64 && !arm64) {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vlibc_process_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	for compiler in ['gcc', 'clang'] {
		os.find_abs_path_of_executable(compiler) or { continue }
		for production in [false, true] {
			for flags in [['-shim-libc'], ['-shim-libc', '-ldflags', '-static']] {
				output := os.join_path(root, '${compiler}_${production}_${flags.len}')
				mut command := ['-no-retry-compilation', '-cc', compiler, '-o', output]
				command << flags
				if production { command << '-prod' }
				command << os.join_path(@VEXEROOT, 'vlib/builtin/testdata/freestanding_process/main.c.v')
				built := cmdexec.run(@VEXE, command)
				assert built.exit_code == 0, built.output
				result := cmdexec.run(output, [])
				assert result.exit_code == 0 && result.output == 'process compatibility ok\n', '${compiler}/${production}/${flags}: ${result.exit_code} ${result.output}'
			}
		}
	}
}

fn test_freestanding_process_return_exit_and_worker_panic_terminate_all_threads() ! {
	$if !linux || (!amd64 && !arm64) {
		return
	}
	work := os.join_path(os.vtmp_dir(), 'freestanding_exit_${os.getpid()}')
	os.mkdir_all(work)!
	defer { os.rmdir_all(work) or {} }
	source := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'testdata', 'freestanding_process_exit', 'main.v')
	for role in ['debug', 'prod'] {
		program := os.join_path(work, role)
		mut command := [@VEXE, '-no-retry-compilation', '-cc', 'clang', '-freestanding',
			'-enable-globals', '-d', 'vlibc', '-o', program]
		if role == 'prod' { command << '-prod' }
		command << source
		built := os.exec(command)
		assert built.exit_code == 0, built.output
		for mode, expected in {
			'return':       0
			'main-exit':    7
			'worker-exit':  8
			'worker-panic': 1
		} {
			mut child := os.new_process(program)
			child.set_args([mode])
			child.set_redirect_stdio_merged()
			child.run()
			deadline := time.sys_mono_now() + u64(5 * time.second)
			for child.is_alive() && time.sys_mono_now() < deadline { time.sleep(time.millisecond) }
			timed_out := child.is_alive()
			if timed_out { child.signal_kill() }
			child.wait()
			text := child.stdout_slurp()
			child.close()
			assert !timed_out, '${role}/${mode}: surviving worker after process termination'
			assert child.code == expected, '${role}/${mode}: ${child.code}: ${text}'
			if mode == 'worker-panic' {
				assert text.contains('worker process panic probe'), text
			}
		}
	}
}
