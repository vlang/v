import os
import time

const macos_main_thread_program = 'import os

struct Identity {
	id u64
	main bool
}

fn identity() Identity {
	return Identity{bf_gettid(), os.is_main_thread()}
}

fn require_identity(ok bool) {
	if !ok { exit(95) }
}

fn main() {
	main_id := bf_gettid()
	require_identity(main_id != 0 && os.is_main_thread())
	for _ in 0 .. 4 {
		task := spawn identity()
		worker := task.wait()
		require_identity(worker.id != 0 && worker.id != main_id && !worker.main)
		require_identity(bf_gettid() == main_id && os.is_main_thread())
	}
	println("Darwin main-thread identity ok")
}
'

fn test_macos_signal_identity_selects_kernel_only_for_raw_amd64() ! {
	root := os.join_path(os.vtmp_dir(), 'macos_signal_identity_selection_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import os\nfn main() { println(os.is_main_thread()) }\n')!
	for target_os in ['macos', 'ios'] {
		for arch in ['amd64', 'arm64'] {
			for freestanding in [false, true] {
				output := os.join_path(root, '${target_os}_${arch}_${freestanding}.c')
				mut command := [@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none', '-os',
					target_os, '-arch', arch]
				if freestanding { command << '-freestanding' }
				command << ['-o', output, source]
				built := os.exec(command)
				assert built.exit_code == 0, '${target_os}, ${arch}, freestanding=${freestanding}: ${built.output}'
				code := os.read_file(output)!
				// iOS currently selects signal_default.c.v, rather than Darwin's
				// helper. Preserve that backend's existing identity selection too.
				definition := if target_os == 'ios' {
					'bool os__is_main_thread(void) {'
				} else {
					'u64 os__signal_thread_id(void) {'
				}
				start := code.index(definition) or {
					return error('missing Darwin thread identity definition in ${output}')
				}
				body := code[start..].all_before('\n}')
				if target_os == 'ios' && freestanding {
					assert !code.contains('u64 os__signal_thread_id(void) {'), target_os
					assert body.contains('return os__g_main_thread_id == bf_gettid();'), body
				} else if target_os == 'macos' && freestanding && arch == 'amd64' {
					assert body.contains('bf_gettid()'), body
					assert !body.contains('pthread_self()'), body
				} else {
					assert body.contains('pthread_self()'), body
					assert !body.contains('bf_gettid()'), body
				}
			}
		}
	}
}

fn test_macos_raw_main_thread_identity_survives_worker_lifetimes() ! {
	$if !macos || !amd64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'macos_raw_main_thread_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, macos_main_thread_program)!
	for production in [false, true] {
		binary := os.join_path(root, if production { 'prod' } else { 'debug' })
		mut command := [@VEXE, '-no-retry-compilation', '-cc', 'clang', '-freestanding', '-gc',
			'none', '-o', binary]
		if production { command << '-prod' }
		command << source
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
		assert !expired && code == 0 && output.trim_space() == 'Darwin main-thread identity ok', output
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

const macos_standalone_startup_program = "import os

fn finish() {
	println('finished')
}

fn main() {
	assert os.args.len == 3
	assert os.args[1] == 'first'
	assert os.args[2] == 'two words'
	at_exit(finish) or { panic(err) }
	println(os.args[1])
	println(os.args[2])
	println('ready')
}
"

fn test_macos_amd64_freestanding_initial_stack_and_exit() ! {
	$if !macos || !amd64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'macos_standalone_startup_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, macos_standalone_startup_program)!
	vexe := os.getenv_opt('VEXE') or { @VEXE }
	for production in [false, true] {
		binary := os.join_path(root, if production { 'prod' } else { 'debug' })
		mut command := [vexe, '-no-retry-compilation', '-cc', 'clang', '-freestanding', '-gc',
			'none', '-o', binary]
		if production {
			command << '-prod'
		}
		command << source
		build := os.exec(command)
		assert build.exit_code == 0, build.output
		mut process := os.new_process(binary)
		process.set_args(['first', 'two words'])
		process.set_redirect_stdio()
		process.run()
		watch := time.new_stopwatch()
		for process.is_alive() && watch.elapsed() < 10 * time.second {
			time.sleep(time.millisecond)
		}
		expired := process.is_alive()
		if expired {
			process.signal_kill()
		}
		process.wait()
		output := process.stdout_slurp() + process.stderr_slurp()
		code := process.code
		process.close()
		assert !expired && code == 0, output
		assert output == 'first\ntwo words\nready\nfinished\n', output
		commands := os.exec(['otool', '-l', binary])
		assert commands.exit_code == 0, commands.output
		assert commands.output.contains('cmd LC_UNIXTHREAD'), commands.output
		for forbidden in ['LC_LOAD_DYLINKER', 'LC_LOAD_DYLIB', 'LC_LOAD_WEAK_DYLIB', 'LC_REEXPORT_DYLIB',
			'LC_LOAD_UPWARD_DYLIB', 'LC_LAZY_LOAD_DYLIB'] {
			assert !commands.output.contains('cmd ${forbidden}'), commands.output
		}
		undefined := os.exec(['nm', '-u', binary])
		assert undefined.exit_code == 0, undefined.output
		assert undefined.output.trim_space() == '', undefined.output
	}
}

fn test_macos_vlibc_threads_select_raw_or_host_runtime() ! {
	work := os.join_path(os.vtmp_dir(), 'macos_vlibc_selection_${os.getpid()}')
	os.mkdir_all(work)!
	defer { os.rmdir_all(work) or {} }
	source := os.join_path(@VEXEROOT, 'vlib/builtin/testdata/macos_vlibc_threads/main.v')
	for role in ['raw', 'arm64', 'explicit_host', 'shared', 'object'] {
		output := os.join_path(work, '${role}.c')
		mut command := [@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none', '-os', 'macos',
			'-arch', if role == 'arm64' { 'arm64' } else { 'amd64' }, '-freestanding', '-enable-globals',
			'-d', 'vlibc']
		match role {
			'explicit_host' { command << ['-d', 'v_bare_no_startup'] }
			'shared' { command << '-shared' }
			'object' { command << '-is_o' }
			else {}
		}
		command << ['-o', output, source]
		built := os.exec(command)
		assert built.exit_code == 0, '${role}: ${built.output}'
		code := os.read_file(output)!
		if role == 'raw' {
			assert code.contains('t.thread = bare_thread_create('), role
			assert !code.contains('pthread_create(&t.thread,'), role
			assert !code.contains('pthread_join(t->thread,'), role
		} else {
			assert code.contains('pthread_create(&t.thread,'), role
			assert code.contains('pthread_join(t->thread,'), role
			assert !code.contains('t.thread = bare_thread_create('), role
		}
	}
}

fn test_macos_vlibc_thread_ownership_and_raw_imports() ! {
	$if !macos {
		return
	}
	work := os.join_path(os.vtmp_dir(), 'macos_vlibc_threads_${os.getpid()}')
	os.mkdir_all(work)!
	defer { os.rmdir_all(work) or {} }
	source := os.join_path(@VEXEROOT, 'vlib/builtin/testdata/macos_vlibc_threads/main.v')
	for optimized in [false, true] {
		for autofree in [false, true] {
			program := os.join_path(work, 'threads-${optimized}-${autofree}')
			mut command := [@VEXE, '-no-retry-compilation', '-cc', 'clang', '-gc', 'none',
				'-freestanding', '-d', 'vlibc', '-enable-globals']
			if optimized { command << '-prod' }
			if autofree { command << '-autofree' }
			command << ['-o', program, source]
			built := os.exec(command)
			assert built.exit_code == 0, built.output
			mut process := os.new_process(program)
			process.set_redirect_stdio()
			process.run()
			deadline := time.sys_mono_now() + 10 * i64(time.second)
			for process.is_alive() && time.sys_mono_now() < deadline {
				time.sleep(time.millisecond)
			}
			if process.is_alive() { process.signal_kill() }
			process.wait()
			output := process.stdout_slurp() + process.stderr_slurp()
			code := process.code
			process.close()
			assert code == 0 && output == 'vlibc thread ownership passed\n', output
			$if amd64 {
				undefined := os.exec(['nm', '-u', program])
				assert undefined.exit_code == 0 && undefined.output.trim_space() == '', undefined.output
				loads := os.exec(['otool', '-l', program])
				assert loads.exit_code == 0 && !loads.output.contains('LC_LOAD_DYLIB'), loads.output
			}
		}
	}
}

fn test_macos_shared_object_and_hosted_threads_keep_the_hosts_tls() ! {
	root := os.join_path(os.vtmp_dir(), 'macos_thread_selection_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn twice(value int) int { return value * 2 }\nfn main() { task := spawn twice(21); println(task.wait()) }\n')!
	for role in ['hosted', 'shared', 'object', 'explicit_host'] {
		output := os.join_path(root, '${role}.c')
		mut command := [@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none', '-os', 'macos',
			'-arch', 'amd64', '-enable-globals']
		match role {
			'shared' { command << ['-freestanding', '-shared'] }
			'object' { command << ['-freestanding', '-is_o'] }
			'explicit_host' { command << ['-freestanding', '-d', 'v_bare_no_startup'] }
			else {}
		}
		command << ['-o', output, source]
		built := os.exec(command)
		assert built.exit_code == 0, '${role}: ${built.output}'
		code := os.read_file(output)!
		assert code.contains('pthread_create(&result.handle,'), role
		assert !code.contains('v_bare_thread_create(start, arg,'), role
		assert !code.contains('bare_macos_tls_activate('), role
		assert !code.contains('__tlv_bootstrap:'), role
		assert !code.contains('%gs:'), role
	}
}
