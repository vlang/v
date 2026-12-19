// Freestanding process exit, raw thread ownership and library host regressions.
//
// Split from freestanding_process_and_macos_libc_abi_test.v (issue #34350).
import os
import time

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

fn test_freestanding_raw_thread_failure_join_and_late_detach() ! {
	$if (linux && (amd64 || arm64)) || (macos && amd64) {
		work := os.join_path(os.vtmp_dir(), 'freestanding_raw_threads_${os.getpid()}')
		os.mkdir_all(work)!
		defer { os.rmdir_all(work) or {} }
		source := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'testdata', 'freestanding_threads', 'raw.c.v')
		program := os.join_path(work, 'raw')
		compiled := os.exec([@VEXE, '-freestanding', '-gc', 'none', '-enable-globals', '-o', program,
			source])
		assert compiled.exit_code == 0, compiled.output
		code, output := run_freestanding_thread_probe(program, [])
		assert code == 0, output
		assert output.trim_space() == 'freestanding raw thread ownership passed'
	}
}

fn run_freestanding_thread_probe(program string, args []string) (int, string) {
	mut process := os.new_process(program)
	process.set_args(args)
	process.set_redirect_stdio()
	process.run()
	deadline := time.sys_mono_now() + 10 * i64(time.second)
	for process.is_alive() && time.sys_mono_now() < deadline { time.sleep(time.millisecond) }
	if process.is_alive() { process.signal_kill() }
	process.wait()
	output := process.stdout_slurp() + process.stderr_slurp()
	code := process.code
	process.close()
	return code, output
}

fn test_freestanding_library_v_spawn_uses_foreign_host_pthreads() ! {
	$if (linux || macos) && (amd64 || arm64) {
		work := os.join_path(os.vtmp_dir(), 'freestanding_v_threads_host_${os.getpid()}')
		os.mkdir_all(work)!
		defer { os.rmdir_all(work) or {} }
		fixtures := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'testdata', 'freestanding_threads')
		mut library := os.join_path(work, 'libthreads.so')
		$if macos {
			library = os.join_path(work, 'libthreads.dylib')
		}
		compiled := os.exec([@VEXE, '-freestanding', '-gc', 'none', '-shared', '-o', library,
			os.join_path(fixtures, 'library.v')])
		assert compiled.exit_code == 0, compiled.output
		host := os.join_path(work, 'host')
		mut command := ['cc', '-pthread', '-o', host, os.join_path(fixtures, 'host.c')]
		$if linux {
			command << '-ldl'
		}
		linked := os.exec(command)
		assert linked.exit_code == 0, linked.output
		code, output := run_freestanding_thread_probe(host, [library])
		assert code == 0, output
		assert output.trim_space() == 'freestanding library V threads passed'
	}
}
