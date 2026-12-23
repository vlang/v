import os
import time

fn test_msvc_rejects_non_windows_targets_before_c_compilation() {
	root := os.join_path(os.vtmp_dir(), 'msvc_target_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'hello.v')
	os.write_file(source, 'fn main() {}')!
	for target in ['linux', 'macos', 'freebsd'] {
		mut jobs := []thread os.Result{}
		for compiler in ['msvc', 'cl', 'cl.exe'] {
			output := os.join_path(root, '${target}_${compiler}.c')
			jobs << spawn os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-os', target, '-cc',
				compiler, '-o', output, source])
		}
		results := jobs.wait()
		for result in results {
			assert result.exit_code != 0
			assert result.output.contains('MSVC requires a Windows target; cannot compile target `${target}`'), result.output
			assert !result.output.contains('Cannot open include file'), result.output
		}
	}
}

fn test_windows_executable_suffix_does_not_rename_generated_c() {
	root := os.join_path(os.vtmp_dir(), 'windows_c_output_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'hello.v')
	os.write_file(source, 'fn main() { println("hello") }')!
	for backend in ['c'] {
		output := os.join_path(root, 'hello_${backend}')
		result := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none', '-os', 'windows',
			'-b', backend, '-cc', $if windows { 'cc' } $else { '/usr/bin/false' }, '-o', output,
			source])
		$if windows {
			assert result.exit_code == 0, result.output
			assert os.is_file(output + '.exe')
		} $else {
			// C is retained before a deliberately failing compiler, without a Windows SDK.
			assert result.exit_code != 0
		}
		assert os.is_file(output + '.c')
		assert !os.exists(output + '.exe.c')
	}
}

const vinix_selector_vexe = @VEXE
const vinix_selector_test_dir = os.join_path(os.dir(@FILE), 'testdata', 'v3_linker_symbol_cast')
const vinix_codegen_edges_test_dir = os.join_path(os.dir(@FILE), 'testdata',
	'v3_vinix_codegen_edges')

fn test_nofloat_integer_map_formatting_does_not_require_sse() {
	$if !linux || !amd64 {
		return
	}
	os.find_abs_path_of_executable('gcc') or { return }
	root := os.join_path(os.temp_dir(), 'v_nofloat_map_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	input := os.join_path(root, 'main.v')
	output := os.join_path(root, 'map_format')
	os.write_file(input, "fn main() { println({'count': 1}) }\n") or { panic(err) }
	result := os.exec([vinix_selector_vexe, '-no-retry-compilation', '-nocache', '-no-closures',
		'-gc', 'none', '-nofloat', '-cc', 'gcc', '-cflags', '-mno-sse -mno-sse2 -msoft-float',
		'-o', output, input])
	assert result.exit_code == 0, result.output
	run := os.exec([output])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == "{'count': 1}", run.output
}

fn test_v_preserves_vinix_style_selectors_and_linker_symbol_casts() {
	root := os.join_path(os.temp_dir(), 'v_vinix_selectors_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	out := os.join_path(root, 'out.c')
	input := os.join_path(vinix_selector_test_dir, 'main.v')
	result :=
		os.exec([vinix_selector_vexe, '-nocache', '-os', 'vinix', '-target-libc-headers',
			'-enable-globals', '-no-closures', '-o', '${out}', input])
	assert result.exit_code == 0, result.output
	code := os.read_file(out) or { panic(err) }
	assert code.contains('void main__kernel_entry(void)'), code
	assert code.contains('use_pointer(name.str);'), code
	assert !code.contains('closure__'), code
	assert code.contains('u64 address = (u64)((void*)(linker_symbol));'), code
	assert code.contains('u64 text_phys = (address - virtual_base) + physical_base;'), code
	assert code.contains('device__initialise();'), code
	assert !code.contains('device__Device__initialise'), code
}

fn test_v_preserves_vinix_kernel_codegen_edges() {
	root := os.join_path(os.temp_dir(), 'v_vinix_codegen_edges_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	out := os.join_path(root, 'out.c')
	input := os.join_path(vinix_codegen_edges_test_dir, 'main.v')
	result :=
		os.exec([vinix_selector_vexe, '-nocache', '-os', 'vinix', '-arch', 'arm64',
			'-target-libc-headers', '-enable-globals', '-no-closures', '-nofloat', '-o', '${out}',
			input])
	assert result.exit_code == 0, result.output
	code := os.read_file(out) or { panic(err) }
	assert code.contains('u32 __order_snapshot_0 = value;'), code
	assert code.contains('char* __order_snapshot_1 = (char*)(name.str);'), code
	assert code.contains('consume_name(name.str);'), code
	assert code.contains('return consume_order(__order_snapshot_0, __order_snapshot_1, __order_snapshot_2,'), code
	assert code.contains('u64 old = (*(*entry));'), code
	assert !code.contains('u64* old ='), code
	assert code.contains('main__Segment_is_writable(&segments[0])'), code
	assert code.contains('power__Segment__is_writable(&segments[0])'), code
	assert code.contains('v_free(pointer);'), code
	assert !code.contains('main__free('), code
	assert !code.contains('inline bool f32__eq_epsilon('), code
	assert !code.contains('inline string f32__str('), code
	assert !code.contains('inline string f64__str('), code
}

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

struct DarwinIdentityMode {
	arch         string
	freestanding bool
}

fn test_macos_signal_identity_selects_kernel_only_for_raw_amd64() ! {
	root := os.join_path(os.vtmp_dir(), 'macos_signal_identity_selection_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import os\nfn main() { println(os.is_main_thread()) }\n')!
	modes := [
		DarwinIdentityMode{'amd64', false},
		DarwinIdentityMode{'amd64', true},
		DarwinIdentityMode{'arm64', false},
		DarwinIdentityMode{'arm64', true},
	]
	for target_os in ['macos', 'ios'] {
		outputs := modes.map(os.join_path(root, '${target_os}_${it.arch}_${it.freestanding}.c'))
		mut jobs := []thread os.Result{}
		for i, mode in modes {
			mut command := [@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none', '-os',
				target_os, '-arch', mode.arch]
			if mode.freestanding { command << '-freestanding' }
			command << ['-o', outputs[i], source]
			jobs << spawn os.exec(command)
		}
		results := jobs.wait()
		for i, built in results {
			arch := modes[i].arch
			freestanding := modes[i].freestanding
			output := outputs[i]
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
	roles := ['raw', 'arm64', 'explicit_host', 'shared', 'object']
	outputs := roles.map(os.join_path(work, '${it}.c'))
	mut jobs := []thread os.Result{}
	for i, role in roles {
		mut command := [@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none', '-os', 'macos',
			'-arch', if role == 'arm64' { 'arm64' } else { 'amd64' }, '-freestanding', '-enable-globals',
			'-d', 'vlibc']
		match role {
			'explicit_host' { command << ['-d', 'v_bare_no_startup'] }
			'shared' { command << '-shared' }
			'object' { command << '-is_o' }
			else {}
		}
		command << ['-o', outputs[i], source]
		jobs << spawn os.exec(command)
	}
	results := jobs.wait()
	for i, built in results {
		role := roles[i]
		assert built.exit_code == 0, '${role}: ${built.output}'
		code := os.read_file(outputs[i])!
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
		mut jobs := []thread os.Result{}
		mut programs := []string{}
		for autofree in [false, true] {
			program := os.join_path(work, 'threads-${optimized}-${autofree}')
			programs << program
			mut command := [@VEXE, '-no-retry-compilation', '-cc', 'clang', '-gc', 'none',
				'-freestanding', '-d', 'vlibc', '-enable-globals']
			if optimized { command << '-prod' }
			if autofree { command << '-autofree' }
			command << ['-o', program, source]
			jobs << spawn os.exec(command)
		}
		results := jobs.wait()
		for i, built in results {
			program := programs[i]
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
	roles := ['hosted', 'shared', 'object', 'explicit_host']
	outputs := roles.map(os.join_path(root, '${it}.c'))
	mut jobs := []thread os.Result{}
	for i, role in roles {
		mut command := [@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none', '-os', 'macos',
			'-arch', 'amd64', '-enable-globals']
		match role {
			'shared' { command << ['-freestanding', '-shared'] }
			'object' { command << ['-freestanding', '-is_o'] }
			'explicit_host' { command << ['-freestanding', '-d', 'v_bare_no_startup'] }
			else {}
		}
		command << ['-o', outputs[i], source]
		jobs << spawn os.exec(command)
	}
	results := jobs.wait()
	for i, built in results {
		role := roles[i]
		assert built.exit_code == 0, '${role}: ${built.output}'
		code := os.read_file(outputs[i])!
		assert code.contains('pthread_create(&result.handle,'), role
		assert !code.contains('v_bare_thread_create(start, arg,'), role
		assert !code.contains('bare_macos_tls_activate('), role
		assert !code.contains('__tlv_bootstrap:'), role
		assert !code.contains('%gs:'), role
	}
}
