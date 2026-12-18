// Freestanding thread spawn, wait, detach and sync-helper regressions.
//
// Split from freestanding_process_and_macos_libc_abi_test.v (issue #34350).
import os
import time

fn test_freestanding_v_spawn_wait_results_detach_and_context_deadline() ! {
	$if (linux || macos) && (amd64 || arm64) {
		work := os.join_path(os.vtmp_dir(), 'freestanding_v_threads_${os.getpid()}')
		os.mkdir_all(work)!
		defer { os.rmdir_all(work) or {} }
		source := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'testdata', 'freestanding_threads', 'main.v')
		for role in ['debug', 'prod'] {
			program := os.join_path(work, role)
			mut command := [@VEXE, '-freestanding', '-gc', 'none', '-enable-globals']
			if role == 'prod' { command << '-prod' }
			command << ['-o', program, source]
			compiled := os.exec(command)
			assert compiled.exit_code == 0, '${role}: ${compiled.output}'
			code, output := run_freestanding_thread_probe(program, [])
			assert code == 0, '${role}: ${output}'
			assert output.trim_space() == 'freestanding V threads passed'
		}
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

fn test_freestanding_detached_teardown_blocks_signal_handlers() ! {
	$if linux && (amd64 || arm64) {
		work := os.join_path(os.vtmp_dir(), 'freestanding_thread_signals_${os.getpid()}')
		os.mkdir_all(work)!
		defer { os.rmdir_all(work) or {} }
		source := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'testdata', 'freestanding_threads', 'signals.c.v')
		for role in ['debug', 'prod'] {
			program := os.join_path(work, role)
			mut command := [@VEXE, '-freestanding', '-gc', 'none', '-enable-globals']
			if role == 'prod' { command << '-prod' }
			command << ['-o', program, source]
			compiled := os.exec(command)
			assert compiled.exit_code == 0, compiled.output
			code, output := run_freestanding_thread_probe(program, [])
			assert code == 0, '${role}: ${output}'
			assert output.trim_space() == 'freestanding thread signal teardown passed'
		}
	}
}

fn test_freestanding_basic_v_spawn_wait_results_and_detach() ! {
	$if (linux || macos) && (amd64 || arm64) {
		work := os.join_path(os.vtmp_dir(), 'freestanding_basic_threads_${os.getpid()}')
		os.mkdir_all(work)!
		defer { os.rmdir_all(work) or {} }
		source := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'testdata', 'freestanding_threads', 'basic.v')
		for role in ['debug', 'prod'] {
			program := os.join_path(work, role)
			mut command := [@VEXE, '-freestanding', '-gc', 'none', '-enable-globals']
			if role == 'prod' { command << '-prod' }
			command << ['-o', program, source]
			compiled := os.exec(command)
			assert compiled.exit_code == 0, compiled.output
			code, output := run_freestanding_thread_probe(program, [])
			assert code == 0, '${role}: ${output}'
			assert output.trim_space() == 'freestanding basic V threads passed'
		}
	}
}

fn test_freestanding_sync_native_thread_helper_and_waitgroup() ! {
	$if (linux || macos) && (amd64 || arm64) {
		work := os.join_path(os.vtmp_dir(), 'freestanding_sync_threads_${os.getpid()}')
		os.mkdir_all(work)!
		defer { os.rmdir_all(work) or {} }
		source := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'testdata', 'freestanding_threads', 'sync_helper.c.v')
		for role in ['debug', 'prod'] {
			program := os.join_path(work, role)
			mut command := [@VEXE, '-freestanding', '-gc', 'none', '-enable-globals']
			if role == 'prod' { command << '-prod' }
			command << ['-o', program, source]
			compiled := os.exec(command)
			assert compiled.exit_code == 0, compiled.output
			code, output := run_freestanding_thread_probe(program, [])
			assert code == 0, '${role}: ${output}'
			assert output.trim_space() == 'freestanding sync thread helper passed'
		}
	}
}
