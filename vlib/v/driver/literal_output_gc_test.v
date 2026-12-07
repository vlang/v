module driver

import os
import time
import v.cmdexec
import v.pref

fn literal_output_gc_test_root() !string {
	root := os.join_path(os.vtmp_dir(), 'v literal output gc ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	return root
}

// remove_literal_output_gc_test_root removes a test root. On Windows an executable that
// has just run can stay locked for a moment (virus scanning), so retry briefly first.
fn remove_literal_output_gc_test_root(root string) {
	mut attempts := 0
	for {
		os.rmdir_all(root) or {
			$if windows {
				attempts++
				if attempts < 50 {
					time.sleep(100 * time.millisecond)
					continue
				}
			}
			panic(err)
		}
		break
	}
}

fn test_minimal_literal_output_supports_boehm_and_no_gc_runtime() {
	root := literal_output_gc_test_root()!
	defer {
		remove_literal_output_gc_test_root(root)
	}
	source := os.join_path(root, 'literal_output.v')
	os.write_file(source, "fn main() { print('\\n') }\n")!
	mut prefs := pref.new_preferences()
	prefs.target = pref.target_from('macos', 'arm64')!
	for mode in ['', 'boehm', 'boehm_full', 'boehm_incr', 'boehm_full_opt', 'boehm_incr_opt',
		'boehm_leak', 'vgc', 'none'] {
		mut defines := []string{}
		mut values := map[string]string{}
		apply_v3_gc_mode(mode, false, mut defines, mut values)!
		prefs.user_defines = defines
		prefs.compile_values = values
		assert input_uses_minimal_literal_output_builtin(source, prefs, false, false) == (mode != 'vgc'), mode
	}
	// Cross/self builds can request a collector while effectively disabling it.
	mut defines := []string{}
	mut values := map[string]string{}
	apply_v3_gc_mode('boehm_full_opt', true, mut defines, mut values)!
	prefs.user_defines = defines
	prefs.compile_values = values
	assert input_uses_minimal_literal_output_builtin(source, prefs, false, false)
}

fn test_minimal_literal_output_builtin_keeps_allocation_and_collector_support_files() {
	for name in ['builtin_d_gcboehm.c.v', 'builtin_d_gcboehm_d_musl.c.v', 'gc_startup_d_gcboehm.c.v',
		'gc_startup_d_v3_backend.v', 'array_d_gcboehm_opt.v', 'map_d_gcboehm_opt.v',
		'builtin_notd_gcboehm.c.v', 'array_notd_gcboehm_opt.v', 'map_notd_gcboehm_opt.v',
		'allocation.c.v', 'arena_budget_notd_no_builtin_arena.c.v', 'arena_notd_no_builtin_arena.c.v',
		'builtin_nix.c.v', 'segfault_handler_nix.c.v'] {
		assert is_minimal_literal_output_builtin_file(os.join_path('builtin', name)), name
	}
	for name in ['float.c.v', 'vgc_d_vgc.c.v', 'gc_startup_d_vgc.c.v'] {
		assert !is_minimal_literal_output_builtin_file(os.join_path('builtin', name)), name
	}
}

fn test_minimal_literal_output_builtin_rejects_portable_snapshots() {
	root := literal_output_gc_test_root()!
	defer { remove_literal_output_gc_test_root(root) }
	source := os.join_path(root, 'literal_output.v')
	os.write_file(source, "fn main() { println('hello') }\n")!
	mut prefs := pref.new_preferences()
	prefs.target = pref.target_from('macos', 'arm64')!
	assert input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	prefs.output_cross_c = true
	assert !input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	prefs.output_cross_c = false
	assert input_uses_minimal_literal_output_builtin(source, prefs, false, false)
}

fn test_minimal_literal_output_gc_keeps_existing_eligibility_gates() {
	root := literal_output_gc_test_root()!
	defer {
		remove_literal_output_gc_test_root(root)
	}
	source := os.join_path(root, 'literal_output.v')
	os.write_file(source, "fn main() { print('hello') }\n")!
	mut prefs := pref.new_preferences()
	prefs.target = pref.target_from('macos', 'arm64')!
	prefs.user_defines = ['gcboehm', 'gcboehm_opt']
	assert input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	assert !input_uses_minimal_literal_output_builtin(source, prefs, true, false)
	assert !input_uses_minimal_literal_output_builtin(source, prefs, false, true)
	prefs.target = pref.target_from('linux', 'arm64')!
	assert input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	for target in ['freebsd', 'openbsd', 'netbsd', 'dragonfly', 'solaris', 'haiku', 'qnx', 'serenity',
		'termux', 'wasm32_emscripten'] {
		prefs.target = pref.target_from(target, if target == 'wasm32_emscripten' {
			'wasm32'
		} else {
			'arm64'
		})!
		assert input_uses_minimal_literal_output_builtin(source, prefs, false, false), target
	}
	prefs.target = pref.target_from('windows', 'amd64')!
	assert input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	os.write_file(source, "fn main() { println('привет') }\n")!
	assert !input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	os.write_file(source, "fn main() { print('hello') }\n")!
	prefs.target = pref.target_from('vinix', 'amd64')!
	assert !input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	prefs.target = pref.target_from('android', 'arm64')!
	assert input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	prefs.target = pref.target_from('ios', 'arm64')!
	assert input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	os.write_file(source, "fn main() { println('100%') }\n")!
	assert !input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	os.write_file(source, "fn main() { print('hello') }\n")!
	prefs.target = pref.target_from('macos', 'arm64')!
	prefs.backend = 'arm64'
	assert !input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	prefs.backend = 'c'
	os.write_file(source, 'fn main() { println(3) }\n')!
	assert !input_uses_minimal_literal_output_builtin(source, prefs, false, false)
}

fn test_minimal_literal_output_native_eligibility() {
	root := literal_output_gc_test_root()!
	defer { remove_literal_output_gc_test_root(root) }
	source := os.join_path(root, 'hello.v')
	os.write_file(source, "fn main() { println('hello') }\n")!
	mut prefs := pref.new_preferences()
	for backend in ['arm64', 'amd64'] {
		prefs.backend = backend
		for target in ['macos', 'linux'] {
			prefs.target = pref.target_from(target, backend)!
			assert input_uses_minimal_literal_output_builtin(source, prefs, false, false)
		}
		prefs.target = pref.target_from('macos', backend)!
		for define in ['gcboehm', 'vgc', 'freestanding', 'noprintln', 'noeprintln',
			'builtin_print_use_fprintf', 'race', 'trace_calls', 'track_heap'] {
			prefs.user_defines = [define]
			assert !input_uses_minimal_literal_output_builtin(source, prefs, false, false), define
		}
		prefs.user_defines = []
		prefs.is_shared = true
		assert !input_uses_minimal_literal_output_builtin(source, prefs, false, false)
		prefs.is_shared = false
		prefs.hot_fn = 'main'
		assert !input_uses_minimal_literal_output_builtin(source, prefs, false, false)
		prefs.hot_fn = ''
		prefs.target = pref.target_from('ios', 'arm64')!
		assert !input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	}
}

fn test_literal_output_keeps_linux_backtrace_array_iteration_runtime() {
	root := literal_output_gc_test_root()!
	defer {
		remove_literal_output_gc_test_root(root)
	}
	keys := ['VFLAGS', 'VOSARGS']
	mut old_values := map[string]string{}
	for key in keys {
		if value := os.getenv_opt(key) {
			old_values[key] = value
		}
	}
	defer {
		for key in keys {
			if value := old_values[key] {
				os.setenv(key, value, true)
			} else {
				os.unsetenv(key)
			}
		}
	}
	os.unsetenv('VFLAGS')
	os.unsetenv('VOSARGS')
	vexe := @VEXE
	source := os.join_path(root, 'hello.v')
	os.write_file(source, "fn main() { message := 'Hello, World!'; println(message) }\n")!
	flags := ['-no-retry-compilation', '-nocache', '-show-timings']
	for arch in ['amd64', 'arm64'] {
		c_path := os.join_path(root, 'hello_${arch}.c')
		mut c_args := flags.clone()
		c_args << ['-os', 'linux', '-arch', arch, '-d', 'glibc', '-o', c_path, source]
		generated := cmdexec.run_with_timeout(vexe, c_args, 120_000)
		assert generated.exit_code == 0, generated.output
		output := os.read_file(c_path)!
		assert output.contains('Array_string__join('), c_path
		assert output.contains('array_get(a, '), c_path
		assert output.count('array__get(array ') >= 2, c_path
	}
	bin_path := os.join_path(root, 'hello' + $if windows { '.exe' } $else { '' })
	mut compile_args := flags.clone()
	compile_args << ['-o', bin_path, source]
	compiled := cmdexec.run_with_timeout(vexe, compile_args, 120_000)
	assert compiled.exit_code == 0, compiled.output
	assert !compiled.output.contains('retrying with'), compiled.output
	run := cmdexec.run_with_timeout(bin_path, [], 15_000)
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'Hello, World!', run.output
}

fn test_macos_literal_output_with_gc_has_no_compiler_diagnostics() {
	$if !macos {
		return
	}
	root := literal_output_gc_test_root()!
	defer {
		remove_literal_output_gc_test_root(root)
	}
	// Keep the subprocess independent of the test runner's flags.
	keys := ['VFLAGS', 'VOSARGS', 'VTMP']
	mut old_values := map[string]string{}
	for key in keys {
		if value := os.getenv_opt(key) {
			old_values[key] = value
		}
	}
	defer {
		for key in keys {
			if value := old_values[key] {
				os.setenv(key, value, true)
			} else {
				os.unsetenv(key)
			}
		}
	}
	os.unsetenv('VFLAGS')
	os.unsetenv('VOSARGS')
	// Keep the generated source in the test's own directory for inspection.
	os.setenv('VTMP', root, true)
	vexe := @VEXE
	for mode in ['', 'boehm_full', 'boehm_incr', 'boehm_full_opt', 'boehm_incr_opt', 'boehm_leak',
		'none'] {
		mut compiler_args := ['-no-retry-compilation', '-nocache', '-cc', 'clang']
		if mode.len > 0 {
			compiler_args << ['-gc', mode]
		}
		for index, snippet in [r"print('\n')", r"print('\r\n')"] {
			name := 'literal_${mode}_${index}'
			source := os.join_path(root, '${name}.v')
			os.write_file(source, 'fn main() { ${snippet} }\n')!
			mut args := compiler_args.clone()
			if index == 0 {
				args << ['-keepc', '-o', os.join_path(root, name)]
			}
			args << ['run', source]
			result := cmdexec.run_with_timeout(vexe, args, 120_000)
			assert result.exit_code == 0, result.output
			expected := if index == 0 { [u8(10)] } else { [u8(13), 10] }
			// cmdexec captures both streams without trimming newline bytes.
			assert result.output.bytes() == expected, result.output
			if index == 0 {
				kept := os.ls(root)!.filter(it.starts_with('${name}.') && it.ends_with('.tmp.c'))
				assert kept.len == 1, 'expected retained C for ${name}, got ${kept}'
				output := os.read_file(os.join_path(root, kept[0]))!
				assert !output.contains('v_gc_init();'), mode
				assert !output.contains('v_gc_malloc'), mode
				assert !output.contains('v_gc_register_displacement'), mode
				assert !output.contains('gc_runtime_init();'), mode
			}
		}
		// Allocating programs still need the selected collector's startup and
		// allocation support, even though literal output does not.
		runtime_source := os.join_path(root, 'runtime_${mode}.v')
		os.write_file(runtime_source, 'fn main() {
	mut values := []string{}
	values << "runtime"
	println(values[0])
}
')!
		runtime_c := os.join_path(root, 'runtime_${mode}.c')
		runtime_args := [...compiler_args, '-o', runtime_c, runtime_source]
		generated := cmdexec.run_with_timeout(vexe, runtime_args, 120_000)
		assert generated.exit_code == 0, generated.output
		output := os.read_file(runtime_c)!
		if mode == 'none' {
			assert !output.contains('v_gc_init();'), mode
		} else {
			assert output.contains('v_gc_init();'), mode
			assert output.contains('v_gc_malloc'), mode
			assert output.contains('v_gc_register_displacement'), mode
			assert output.contains('gc_runtime_init();'), mode
		}
	}
}
