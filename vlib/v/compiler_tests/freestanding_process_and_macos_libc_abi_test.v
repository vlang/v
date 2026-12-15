import os
import time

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
	for process.is_alive() && time.sys_mono_now() < deadline { time.sleep(10 * time.millisecond) }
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

fn test_freestanding_macos_v_thread_signal_tls_and_teardown() ! {
	$if macos && amd64 {
		work := os.join_path(os.vtmp_dir(), 'macos_v_thread_signals_${os.getpid()}')
		os.mkdir_all(work)!
		defer { os.rmdir_all(work) or {} }
		source := os.join_path(@VEXEROOT, 'vlib/builtin/testdata/macos_v_threads/signals.c.v')
		for prod in [false, true] {
			program := os.join_path(work, 'signals_${prod}')
			mut command := [@VEXE, '-no-retry-compilation', '-freestanding', '-gc', 'none',
				'-enable-globals', '-cc', 'clang']
			if prod { command << '-prod' }
			command << ['-o', program, source]
			built := os.exec(command)
			assert built.exit_code == 0, built.output
			check_freestanding_macos_thread_imports(program)
			code, output := run_freestanding_thread_probe(program, [])
			assert code == 0 && output.trim_space() == 'macOS V thread signal teardown passed', output
		}
	}
}

fn check_freestanding_macos_thread_imports(program string) {
	$if macos && amd64 {
		undefined := os.exec(['xcrun', 'nm', '-u', program])
		assert undefined.exit_code == 0 && undefined.output.trim_space() == '', undefined.output
		commands := os.exec(['xcrun', 'otool', '-l', program])
		assert commands.exit_code == 0 && commands.output.contains('LC_UNIXTHREAD'), commands.output
		assert !commands.output.contains('LC_LOAD_DYLIB')
		assert !commands.output.contains('LC_LOAD_DYLINKER')
	}
}

fn test_freestanding_sync_waits_and_io_pipe() ! {
	$if !linux || (!amd64 && !arm64) {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'freestanding_sync_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	fixtures := os.join_path(@VMODROOT, 'vlib/sync/testdata/freestanding')
	for production in [false, true] {
		for with_vlibc in [false, true] {
			output := os.join_path(root, 'sync_${production}_${with_vlibc}')
			mut command := [@VEXE, '-no-retry-compilation', '-b', 'c', '-cc', 'clang', '-freestanding',
				'-gc', 'none', '-cstrict', '-o', output]
			if production { command << '-prod' }
			if with_vlibc { command << ['-d', 'vlibc'] }
			command << os.join_path(fixtures, 'main.c.v')
			built := os.exec(command)
			assert built.exit_code == 0, built.output
			ran := run_freestanding_sync_binary(output)
			assert ran.exit_code == 0, ran.output
			assert ran.output.trim_space() == 'freestanding sync ok', ran.output

			command[command.len - 1] = os.join_path(fixtures, 'overflow', 'main.v')
			overflow := os.exec(command)
			assert overflow.exit_code == 0, overflow.output
			failed := run_freestanding_sync_binary(output)
			assert failed.exit_code != 0 && failed.output.contains('semaphore count overflow'), failed.output
		}
	}
}

fn run_freestanding_sync_binary(binary string) os.Result {
	mut process := os.new_process(binary)
	process.set_redirect_stdio()
	process.run()
	defer { process.close() }
	elapsed := time.new_stopwatch()
	mut timed_out := false
	for process.is_alive() {
		if elapsed.elapsed() > 30 * time.second {
			timed_out = true
			process.signal_kill()
			break
		}
		time.sleep(time.millisecond)
	}
	process.wait()
	output := process.stdout_slurp() + process.stderr_slurp()
	return os.Result{
		exit_code: if timed_out { -1 } else { process.code }
		output:    if timed_out { 'timed out after 30 seconds\n' + output } else { output }
	}
}

fn test_macos_amd64_raw_sync_contention_and_deadlines() ! {
	$if !macos || !amd64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'macos_raw_sync_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	fixture := os.join_path(@VMODROOT, 'vlib/builtin/testdata/macos_sync/main.v')
	for prod in [false, true] {
		binary := os.join_path(root, 'sync_${prod}')
		mut command := [@VEXE, '-no-retry-compilation', '-freestanding', '-gc', 'none', '-cc',
			'clang', '-o', binary]
		if prod { command << '-prod' }
		command << fixture
		built := os.exec(command)
		assert built.exit_code == 0, built.output
		mut process := os.new_process(binary)
		process.set_redirect_stdio()
		process.run()
		watch := time.new_stopwatch()
		for process.is_alive() && watch.elapsed() < 15 * time.second {
			time.sleep(time.millisecond)
		}
		expired := process.is_alive()
		if expired { process.signal_kill() }
		process.wait()
		output := process.stdout_slurp() + process.stderr_slurp()
		code := process.code
		process.close()
		assert !expired && code == 0 && output.trim_space() == 'raw macOS synchronization ok', output
		loads := os.exec(['otool', '-l', binary])
		assert loads.exit_code == 0 && !loads.output.contains('LC_LOAD_DYLIB')
			&& !loads.output.contains('LC_LOAD_DYLINKER'), loads.output
		undefined := os.exec(['nm', '-u', binary])
		assert undefined.exit_code == 0 && undefined.output.trim_space() == '', undefined.output
	}
}

fn test_macos_v_clock_policy_with_raw_dispatcher_doubles() ! {
	cc := os.find_abs_path_of_executable('clang') or { return }
	$if !amd64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'macos_v_clock_policy_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	clock_dir := os.join_path(@VMODROOT, 'vlib/builtin/macos_bare')
	fixture := os.join_path(@VMODROOT, 'vlib/builtin/testdata/macos_clocks')
	// Reuse the actual V policy with only its module name changed. SDK ABI
	// declarations and export wrappers are compiled against the host headers.
	for name in ['clocks_d_freestanding.c.v', 'clock_exports_d_freestanding.c.v'] {
		source := os.read_file(os.join_path(clock_dir, name))!
		os.write_file(os.join_path(root, name.replace('_d_freestanding', '')),
			source.replace_once('module builtin', 'module main'))!
	}
	os.cp(os.join_path(clock_dir, 'clock_abi.h'), os.join_path(root, 'clock_abi.h'))!
	for name in ['mock.c.v', 'vectors.v', 'abi_consumer.c', 'abi_consumer.h'] {
		os.cp(os.join_path(fixture, name), os.join_path(root, name))!
	}
	for prod in [false, true] {
		output := os.join_path(root, 'clock_${prod}')
		mut command := [@VEXE, '-no-retry-compilation', '-gc', 'none', '-enable-globals', '-cc',
			cc, '-cflags',
			'-Werror=incompatible-pointer-types -Werror=incompatible-function-pointer-types -Werror=incompatible-pointer-types-discards-qualifiers',
			'-o', output]
		if prod { command << '-prod' }
		command << root
		built := os.exec(command)
		assert built.exit_code == 0, built.output
		ran := os.exec([output])
		assert ran.exit_code == 0 && ran.output.trim_space() == 'V clock policy and ABI ok', ran.output
	}
}

fn test_macos_amd64_v_clocks_use_no_dynamic_libraries() ! {
	$if !macos || !amd64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'macos_native_v_clocks_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	fixture := os.join_path(@VMODROOT, 'vlib/builtin/testdata/macos_clocks/native/main.c.v')
	for prod in [false, true] {
		for mode in ['plain', 'profile', 'trace'] {
			binary := os.join_path(root, 'clock_${prod}_${mode}')
			mut command := [@VEXE, '-no-retry-compilation', '-freestanding', '-gc', 'none', '-cc',
				'clang', '-o', binary]
			if prod { command << '-prod' }
			report := os.join_path(root, 'profile_${prod}.txt')
			if mode == 'profile' { command << ['-profile', report] }
			if mode == 'trace' { command << '-trace-calls' }
			command << fixture
			built := os.exec(command)
			assert built.exit_code == 0, built.output
			ran := macos_v_clock_bounded_run(binary)
			assert ran.exit_code == 0, ran.output
			assert ran.output.contains('raw macOS clock ABI ok'), ran.output
			assert ran.output.contains('raw macOS BF clock ok'), ran.output
			loads := os.exec(['otool', '-l', binary])
			assert loads.exit_code == 0, loads.output
			assert !loads.output.contains('LC_LOAD_DYLIB') && !loads.output.contains('LC_LOAD_DYLINKER'), loads.output
			undefined := os.exec(['nm', '-u', binary])
			assert undefined.exit_code == 0 && undefined.output.trim_space() == '', undefined.output
			if mode == 'profile' {
				contents := os.read_file(report)!
				assert contents.contains('main__main'), contents
				assert !contents.contains('mac_clock_'), contents
				assert !contents.contains('mac_kernel_'), contents
			}
		}
	}
}

fn macos_v_clock_bounded_run(binary string) os.Result {
	mut process := os.new_process(binary)
	process.set_redirect_stdio()
	process.run()
	watch := time.new_stopwatch()
	mut chunks := []string{}
	for process.is_alive() && watch.elapsed() < 20 * time.second {
		// Drain both pipes while the child runs: full tracing may exceed pipe
		// capacity, and must not turn the timeout guard into a false deadlock.
		if data := process.pipe_read(.stdout) { chunks << data }
		if data := process.pipe_read(.stderr) { chunks << data }
		time.sleep(time.millisecond)
	}
	expired := process.is_alive()
	if expired { process.signal_kill() }
	process.wait()
	chunks << process.stdout_slurp()
	chunks << process.stderr_slurp()
	code := if expired { -1 } else { process.code }
	process.close()
	return os.Result{ exit_code: code, output: chunks.join('') }
}

fn test_macos_amd64_v_nanosleep_reports_real_signal_interruption() ! {
	$if !macos || !amd64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'macos_v_clock_signal_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	fixture := os.join_path(@VMODROOT, 'vlib/builtin/testdata/macos_clocks/signal/main.c.v')
	for prod in [false, true] {
		binary := os.join_path(root, 'signal_${prod}')
		mut command := [@VEXE, '-no-retry-compilation', '-freestanding', '-enable-globals', '-gc',
			'none', '-cc', 'clang', '-o', binary]
		if prod { command << '-prod' }
		command << fixture
		built := os.exec(command)
		assert built.exit_code == 0, built.output
		ran := macos_v_clock_bounded_run(binary)
		assert ran.exit_code == 0 && ran.output.trim_space() == 'raw macOS nanosleep interruption ok', ran.output
		loads := os.exec(['otool', '-l', binary])
		assert loads.exit_code == 0 && !loads.output.contains('LC_LOAD_DYLIB')
			&& !loads.output.contains('LC_LOAD_DYLINKER'), loads.output
		undefined := os.exec(['nm', '-u', binary])
		assert undefined.exit_code == 0 && undefined.output.trim_space() == '', undefined.output
	}
}

const macos_libc_helpers = ['bare_macos_posix_io_result', 'bare_macos_posix_read',
	'bare_macos_posix_write', 'bare_macos_posix_isatty', 'bare_macos_memchr', 'bare_macos_abort_mask',
	'bare_macos_abort_initial_mask', 'bare_macos_abort_delivery_wait', 'bare_macos_abort_trap',
	'bare_macos_abort', 'bare_macos_assert_write', 'bare_macos_assert_text', 'bare_macos_assert_line',
	'bare_macos_assert_rtn', 'read', 'write', 'isatty', 'memchr', 'abort', '__assert_rtn']

// Run the actual Darwin-generated V policy through independent SDK prototypes.
// Only the kernel/clock transport is doubled; the native test below covers it.
fn test_macos_libc_generated_policy_and_c_abi() ! {
	$if !linux || !amd64 {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	work := os.join_path(os.vtmp_dir(), 'macos_libc_policy_${os.getpid()}')
	os.mkdir_all(work)!
	defer { os.rmdir_all(work) or {} }
	source := os.join_path(work, 'main.v')
	// Import the real termios module as well: the file-local opaque SDK view
	// must coexist with its richer V declaration without changing C's layout.
	os.write_file(source, 'import term.termios\nfn main() { t := termios.Termios{}; println(t.c_iflag) }\n')!
	for autofree in [false, true] {
		for optimized in [false, true] {
			output := os.join_path(work, 'generated.c')
			mut command := [@VEXE, '-no-retry-compilation', '-gc', 'none', '-os', 'macos', '-arch',
				'amd64', '-freestanding', '-d', 'no_main', '-o', output]
			if optimized { command << '-prod' }
			if autofree { command << '-autofree' }
			command << source
			build := os.exec(command)
			assert build.exit_code == 0, build.output
			code := os.read_file(output)!
			os.write_file(os.join_path(work, 'generated_libc.h'), macos_libc_header(code))!
			binary := os.join_path(work, 'oracle')
			fixture := os.join_path(@VEXEROOT, 'vlib/builtin/testdata/macos_libc_abi/policy.c')
			compiled := os.exec([clang, '-std=gnu11', '-ffreestanding', '-fno-builtin',
				'-fno-stack-protector', '-Wall', '-Wextra', '-Werror',
				if optimized { '-O3' } else { '-O0' }, '-I', work, fixture, '-pthread', '-o', binary])
			assert compiled.exit_code == 0, compiled.output
			run := os.exec([binary])
			assert run.exit_code == 0 && run.output.trim_space() == 'V Darwin libc ABI policy ok', 'autofree=${autofree} optimized=${optimized}: ${run.output}'
		}
	}
}

fn macos_libc_definition(code string, name string) string {
	for line in code.split_into_lines() {
		if !line.starts_with('\t') && line.ends_with(' {')
			&& (line.contains(' ${name}(') || line.contains(' (${name})(')) {
			return line + code.all_after(line).all_before('\n}\n') + '\n}\n'
		}
	}
	assert false, 'missing generated function ${name}'
	return ''
}

fn macos_libc_header(code string) string {
	mut header := ''
	// Generated bodies use the preamble's null pointer constant; carry over its
	// exact definition instead of redefining it in the policy oracle.
	null_marker := '#if !defined(V_NULL)\n'
	null_end := '\n#endif\n#endif\n'
	null_start := code.index(null_marker) or { panic('missing V_NULL definition') }
	null_stop := code.index_after(null_end, null_start) or { panic('unterminated V_NULL definition') }
	header += code[null_start..null_stop + null_end.len]
	for line in code.split_into_lines() {
		if line.starts_with('typedef void (*_fn_ptr_')
			&& (line.ends_with(')(i32);') || line.ends_with(')(void);')) {
			header += line + '\n'
		}
		if line.starts_with('#define builtin__mac_nr_')
			&& (line.contains('_read ') || line.contains('_write ') || line.contains('_ioctl ')) {
			header += line + '\n'
		}
	}
	for name in ['BareMacSignalAction', 'FSysClockStamp'] {
		header += 'typedef struct ${name} ${name};\nstruct ${name} {'
		header += code.all_after('struct ${name} {').all_before('\n};') + '\n};\n'
	}
	header += 'u32 mac_kernel_thread_self(void);\ni32 mac_kernel_bsd_call6(u32, u64, u64, u64, u64, u64, u64, u64 *);\ni64 mac_clock_sleep_native(FSysClockStamp, FSysClockStamp *);\n'
	// Preserve V's real forward declarations, including external linkage for
	// inline helpers and SDK-selected const/ptrdiff_t/size_t export signatures.
	for name in macos_libc_helpers {
		mut found := false
		for line in code.split_into_lines() {
			if !line.starts_with('\t') && line.ends_with(';')
				&& (line.contains(' ${name}(') || line.contains(' (${name})('))
				&& !line.starts_with('V_CRT_LINKAGE ') {
				header += line + '\n'
				found = true
				break
			}
		}
		assert found, 'missing generated declaration ${name}'
	}
	for name in macos_libc_helpers {
		definition := macos_libc_definition(code, name)
		for forbidden in ['_vinit', '_vno_main_init_caller', 'builtin___v_panic', 'v_fixed_index',
			'_PROF_FN_START', 'trace_calls__on_call', 'builtin__free(', 'builtin__malloc('] {
			assert !definition.contains(forbidden), definition
		}
		header += definition
	}
	return header
}

fn test_macos_libc_platform_and_instrumentation_selection() ! {
	work := os.join_path(os.vtmp_dir(), 'macos_libc_selection_${os.getpid()}')
	os.mkdir_all(work)!
	defer { os.rmdir_all(work) or {} }
	source := os.join_path(work, 'main.v')
	os.write_file(source, 'fn main() {}\n')!
	for role in ['raw', 'arm64', 'hosted', 'syscalls', 'object', 'shared', 'explicit_host'] {
		output := os.join_path(work, '${role}.c')
		mut command := [@VEXE, '-no-retry-compilation', '-gc', 'none', '-os', 'macos', '-arch',
			if role == 'arm64' { 'arm64' } else { 'amd64' }]
		if role == 'syscalls' {
			command << '-syscalls'
		} else if role != 'hosted' {
			command << '-freestanding'
		}
		if role == 'raw' { command << ['-profile', '-trace-calls', '-d', 'no_main'] }
		if role == 'object' { command << '-is_o' }
		if role == 'shared' { command << '-shared' }
		if role == 'explicit_host' { command << ['-d', 'v_bare_no_startup'] }
		command << ['-o', output, source]
		build := os.exec(command)
		assert build.exit_code == 0, build.output
		code := os.read_file(output)!
		assert code.contains('bare_macos_posix_read(') == (role == 'raw'), role
		assert code.contains('bare_macos_assert_rtn(') == (role == 'raw'), role
		assert code.contains('bare_macos_memchr(') == (role in ['raw', 'object', 'shared',
			'explicit_host']), role
		if role == 'raw' { macos_libc_header(code) }
	}
}

fn test_macos_native_libc_and_abnormal_termination() ! {
	$if !macos || !amd64 {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	work := os.join_path(os.vtmp_dir(), 'macos_libc_native_${os.getpid()}')
	os.mkdir_all(work)!
	defer { os.rmdir_all(work) or {} }
	fixture := os.join_path(@VEXEROOT, 'vlib/builtin/testdata/macos_libc_abi/native')
	controller := os.join_path(work, 'controller')
	compiled := os.exec([clang, '-std=gnu11', '-Wall', '-Wextra', '-Werror',
		os.join_path(fixture, 'controller.c'), '-o', controller])
	assert compiled.exit_code == 0, compiled.output
	for optimized in [false, true] {
		binary := os.join_path(work, if optimized { 'prod' } else { 'debug' })
		mut command := [@VEXE, '-no-retry-compilation', '-gc', 'none', '-freestanding', '-cc',
			clang, '-o', binary]
		if optimized { command << '-prod' }
		command << os.join_path(fixture, 'main.c.v')
		build := os.exec(command)
		assert build.exit_code == 0, build.output
		mut process := os.new_process(controller)
		process.set_args([binary])
		process.set_redirect_stdio()
		process.run()
		watch := time.new_stopwatch()
		for process.is_alive() && watch.elapsed() < 30 * time.second {
			time.sleep(time.millisecond)
		}
		expired := process.is_alive()
		if expired { process.signal_kill() }
		process.wait()
		output := process.stdout_slurp() + process.stderr_slurp()
		status := process.code
		process.close()
		assert !expired && status == 0, output
		assert output.trim_space() == 'V Darwin native libc ABI and abnormal termination ok', output
		loads := os.exec(['otool', '-l', binary])
		assert loads.exit_code == 0, loads.output
		for forbidden in ['LC_LOAD_DYLINKER', 'LC_LOAD_DYLIB', 'LC_LOAD_WEAK_DYLIB', 'LC_REEXPORT_DYLIB',
			'LC_LOAD_UPWARD_DYLIB', 'LC_LAZY_LOAD_DYLIB'] {
			assert !loads.output.contains('cmd ${forbidden}'), loads.output
		}
		undefined := os.exec(['nm', '-u', binary])
		assert undefined.exit_code == 0 && undefined.output.trim_space() == '', undefined.output
	}
}

// Execute the actual generated V byte helpers through their C ABI on Linux.
// Darwin startup, traps, and TLS registration have their own target-host tests.
fn test_macos_amd64_generated_v_memory_exports() ! {
	$if !linux {
		return
	}
	cc := os.find_abs_path_of_executable('clang') or { return }
	work := os.join_path(os.vtmp_dir(), 'macos_v_memory_${os.getpid()}')
	os.mkdir_all(work)!
	defer { os.rmdir_all(work) or {} }
	source := os.join_path(work, 'main.v')
	os.write_file(source, 'fn main() { println(bf_last_errno()) }\n')!
	for optimized in [false, true] {
		generated := os.join_path(work, 'macos.c')
		mut command := [@VEXE, '-no-retry-compilation', '-gc', 'none', '-os', 'macos', '-arch',
			'amd64', '-freestanding', '-o', generated, source]
		if optimized { command << '-prod' }
		result := os.exec(command)
		assert result.exit_code == 0, result.output
		c_source := os.read_file(generated)!
		functions := macos_memory_functions(c_source)
		mut definitions := '#include <stddef.h>\n#include <stdint.h>\ntypedef uint8_t u8;\ntypedef int32_t i32;\ntypedef int64_t i64;\n'
		for cell in ['bf_native_errno_cell', 'bf_last_errno_cell'] {
			mut found := false
			for line in c_source.split_into_lines() {
				if line.starts_with('_Thread_local ') && line.contains(' ${cell}') {
					definitions += line + '\n'
					found = true
					break
				}
			}
			assert found, 'missing generated C TLS cell ${cell}'
		}
		for definition in functions {
			definitions += definition.all_before('{').trim_space() + ';\n'
		}
		for definition in functions { definitions += definition + '\n' }
		os.write_file(os.join_path(work, 'generated_memory.c'), definitions)!
		oracle := os.join_path(@VEXEROOT, 'vlib', 'v', 'compiler_tests', 'testdata', 'macos_memory_exports', 'oracle.c')
		binary := os.join_path(work, 'oracle')
		compiled := os.exec([cc, '-std=c11', '-D_GNU_SOURCE', '-ffreestanding', '-fno-builtin',
			'-fno-stack-protector', '-Wall', '-Wextra', '-Werror',
			if optimized { '-O3' } else { '-O0' }, '-I', work, oracle, '-pthread', '-o', binary])
		assert compiled.exit_code == 0, compiled.output
		run := os.exec([binary])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'generated V macOS memory C ABI and errno passed'
	}

	// These leaf operations must remain callable before profiling/tracing or TLS
	// initialization. Instrumented callers must not instrument the leaf chain.
	instrumented := os.join_path(work, 'instrumented.c')
	result := os.exec([@VEXE, '-no-retry-compilation', '-gc', 'none', '-os', 'macos', '-arch',
		'amd64', '-freestanding', '-profile', '-trace-calls', '-o', instrumented, source])
	assert result.exit_code == 0, result.output
	for definition in macos_memory_functions(os.read_file(instrumented)!) {
		if definition.contains('bf_last_errno(') { continue }
		assert !definition.contains('_PROF_FN_START'), definition
		assert !definition.contains('trace_calls__on_call'), definition
	}

	// An embedding host owns its native errno accessor and native TLS.
	embedded := os.join_path(work, 'embedded.c')
	embedded_result := os.exec([@VEXE, '-no-retry-compilation', '-gc', 'none', '-os', 'macos',
		'-arch', 'amd64', '-freestanding', '-d', 'v_bare_no_startup', '-o', embedded, source])
	assert embedded_result.exit_code == 0, embedded_result.output
	assert !os.read_file(embedded)!.contains('bare_macos_errno_pointer(')

	// The user-supported ARM64 platform keeps its libSystem implementations.
	arm := os.join_path(work, 'arm.c')
	arm_result := os.exec([@VEXE, '-no-retry-compilation', '-gc', 'none', '-os', 'macos', '-arch',
		'arm64', '-freestanding', '-o', arm, source])
	assert arm_result.exit_code == 0, arm_result.output
	arm_source := os.read_file(arm)!
	assert !arm_source.contains('bare_macos_memcpy(')
	assert !arm_source.contains('bare_macos_errno_pointer(')
}

fn macos_memory_functions(source string) []string {
	mut result := []string{}
	for name in ['v_memcpy', 'v_memmove', 'v_memset', 'v_memcmp', 'v_strlen', 'bare_macos_memcpy',
		'bare_macos_memmove', 'bare_macos_memset', 'bare_macos_memcmp', 'bare_macos_strlen',
		'bare_macos_bzero', 'bare_macos_internal_bzero', 'bare_macos_errno_pointer', 'memcpy',
		'memmove', 'memset', 'memcmp', 'strlen', 'bzero', '__bzero', '__error', 'bf_last_errno'] {
		mut collecting := false
		mut definition := ''
		mut depth := 0
		for line in source.split_into_lines() {
			if !collecting && (line.contains(' ${name}(') || line.contains(' (${name})(')) && line.ends_with(' {') {
				collecting = true
			}
			if !collecting { continue }
			definition += line + '\n'
			depth += line.count('{') - line.count('}')
			if depth == 0 { break }
		}
		assert collecting && depth == 0, 'missing generated function ${name}'
		result << definition
	}
	return result
}

fn test_macos_amd64_shared_host_retains_its_c_errno() ! {
	$if !macos {
		return
	}
	$if !amd64 {
		return
	}
	cc := os.find_abs_path_of_executable('clang') or { return }
	work := os.join_path(os.vtmp_dir(), 'macos_host_errno_${os.getpid()}')
	os.mkdir_all(work)!
	defer { os.rmdir_all(work) or {} }
	source := os.join_path(work, 'library.c.v')
	os.write_file(source, '#include <errno.h>
fn C.__error() &i32
@[export: "read_host_errno"; no_profile; no_trace]
fn read_host_errno() i32 { return unsafe { *C.__error() } }
')!
	library := os.join_path(work, 'library.dylib')
	compiled := os.exec([@VEXE, '-no-retry-compilation', '-gc', 'none', '-cc', cc, '-freestanding',
		'-shared', '-d', 'v_bare_no_startup', '-o', library, source])
	assert compiled.exit_code == 0, compiled.output
	host_source := os.join_path(work, 'host.c')
	os.write_file(host_source, '#include <assert.h>
#include <dlfcn.h>
#include <errno.h>
#include <stdint.h>
#include <unistd.h>
int main(int argc, char **argv) {
 assert(argc == 2);
 void *library = dlopen(argv[1], RTLD_NOW | RTLD_LOCAL);
 assert(library != 0);
 int32_t (*read_error)(void) = (int32_t (*)(void))dlsym(library, "read_host_errno");
 assert(read_error != 0);
 errno = EACCES;
 assert(read_error() == EACCES);
 errno = 0;
 assert(close(-1) == -1 && errno == EBADF);
 assert(read_error() == EBADF);
 assert(dlclose(library) == 0);
 return 0;
}
')!
	host := os.join_path(work, 'host')
	linked := os.exec([cc, '-Wall', '-Wextra', '-Werror', host_source, '-o', host])
	assert linked.exit_code == 0, linked.output
	run := os.exec([host, library])
	assert run.exit_code == 0, run.output
}
