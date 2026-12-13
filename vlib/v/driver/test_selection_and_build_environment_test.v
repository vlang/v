module driver

import os
import time
import v.cmdexec
import v.pref

fn js_test_skip_root() !string {
	root := os.join_path(os.vtmp_dir(), 'v js test skip ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	return root
}

fn test_js_test_selection_is_disabled_on_every_target() {
	root := js_test_skip_root()!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	js_test := os.join_path(root, 'int_test.js.v')
	native_test := os.join_path(root, 'native_test.v')
	js_source := os.join_path(root, 'helper.js.v')
	os.write_file(js_test, 'this is deliberately invalid V source\n')!
	os.write_file(native_test, 'fn test_native() { assert true }\n')!
	os.write_file(js_source, 'fn main() {}\n')!
	for target_os in ['windows', 'macos', 'linux', 'freebsd', 'openbsd', 'netbsd', 'dragonfly',
		'android', 'termux', 'ios', 'solaris', 'qnx', 'haiku', 'serenity', 'vinix', 'wasm32_emscripten'] {
		arch := if target_os == 'wasm32_emscripten' { 'wasm32' } else { 'amd64' }
		target := pref.target_from(target_os, arch)!
		for backend in ['c', 'fastc', 'arm64', 'wasm', 'eval', 'js'] {
			assert !pref.is_test_file_for_backend(js_test, backend)
			assert !pref.is_test_file_for_platform(js_test, backend, target)
			assert pref.get_test_v_files_from_dir_for_target(root, [], backend, target) == [native_test]
			for is_test_command in [false, true] {
				assert v3_direct_test_input_is_incompatible(is_test_command, js_test, backend,
					target, 'clang', false, [])
			}
			assert !v3_direct_test_input_is_incompatible(false, native_test, backend, target,
				'clang', false, [])
			assert !v3_direct_test_input_is_incompatible(false, js_source, backend, target,
				'clang', false, [])
		}
	}
	// Other backend-qualified tests keep their existing selection rules.
	assert pref.is_test_file_for_backend('native_test.c.v', 'c')
	assert pref.is_test_file_for_backend('native_test.wasm.v', 'wasm')
	assert !v3_direct_test_input_is_incompatible(false, os.join_path(root, 'missing_test.js.v'),
		'c', pref.host_target(), 'clang', false, [])
}

fn test_direct_js_test_commands_skip_before_parsing() {
	root := js_test_skip_root()!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	source := os.join_path(root, 'int_test.js.v')
	os.write_file(source, 'this is deliberately invalid V source\n')!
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
	cc := $if windows { 'gcc' } $else { 'cc' }
	for backend in ['c', 'js'] {
		// The explicit JS backend returns before the normal backend test filter.
		// `test` is covered by vtest_test.v, since the launcher dispatches it to vtest.
		for command in ['', 'run'] {
			mut args := ['-no-retry-compilation', '-nocache', '-cc', cc, '-b', backend]
			if command.len > 0 {
				args << command
			}
			args << source
			result := cmdexec.run_with_timeout(vexe, args, 120_000)
			assert result.exit_code == 0, result.output
			assert result.output.trim_space() == 'SKIP ${source}', result.output
		}
		quiet := cmdexec.run_with_timeout(vexe, ['-no-retry-compilation', '-silent', '-cc', cc,
			'-b', backend, source], 120_000)
		assert quiet.exit_code == 0, quiet.output
		assert quiet.output == '', quiet.output
	}
	// Match the command emitted by testing.TestSession, including an output path.
	output := os.join_path(root, 'unexpected.js')
	result := cmdexec.run_with_timeout(vexe, ['-no-retry-compilation', '-skip-running', '-b', 'js',
		'-o', output, source], 120_000)
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == 'SKIP ${source}', result.output
	assert !os.exists(output)
	assert !os.exists(source[..source.len - 2])
	assert !os.exists(source[..source.len - 2] + '.js')
	// Do not disable the limited compatibility generator for non-test programs.
	program := os.join_path(root, 'literal.v')
	os.write_file(program, "fn main() { println('still supported') }\n")!
	compiled := cmdexec.run_with_timeout(vexe, ['-no-retry-compilation', '-b', 'js', '-o', output,
		program], 120_000)
	assert compiled.exit_code == 0, compiled.output
	assert os.read_file(output)!.contains('console.log(')
}

const facts_env_name = 'VBUILD_FACTS'
const defines_env_name = 'VBUILD_DEFINES'

fn restore_build_environment_variable(name string, old_value string, was_set bool) {
	if was_set {
		os.setenv(name, old_value, true)
	} else {
		os.unsetenv(name)
	}
}

// with_clean_build_environment runs callback without the inherited facts, defines
// and CI job name, which test_build_environment would otherwise merge into its result.
fn with_clean_build_environment(callback fn ()) {
	names := [facts_env_name, defines_env_name, 'GITHUB_JOB']
	old_values := names.map(os.getenv(it))
	were_set := names.map(it in os.environ())
	defer {
		for i, name in names {
			restore_build_environment_variable(name, old_values[i], were_set[i])
		}
	}
	for name in names {
		os.unsetenv(name)
	}
	callback()
}

fn test_default_options_describe_the_host() {
	with_clean_build_environment(fn () {
		environment := vtest_build_environment(@VEXEROOT, [])
		host := pref.host_target()
		assert host.os in environment.facts, environment.facts.str()
		assert host.arch in environment.facts, environment.facts.str()
		assert 'prod' !in environment.facts, environment.facts.str()
		compilers := environment.facts.filter(it in ['tinyc', 'gcc', 'clang', 'msvc', 'mingw',
			'cplusplus'])
		assert compilers.len == 1, environment.facts.str()
		assert environment.defines.filter(it !in ['glibc', 'musl']) == []
	})
}

fn test_prod_is_a_fact() {
	with_clean_build_environment(fn () {
		assert 'prod' in vtest_build_environment(@VEXEROOT, ['-prod']).facts
	})
}

fn test_race_is_a_define_and_never_uses_tcc() {
	with_clean_build_environment(fn () {
		environment := vtest_build_environment(@VEXEROOT, ['-race'])
		assert 'race' in environment.defines, environment.defines.str()
		assert 'tinyc' !in environment.facts, environment.facts.str()
	})
}

// -prod cannot use TCC, so on Windows the compiler a `-prod` build names no `-cc` for is
// MSVC, clang or gcc, and `// vtest build:` expressions must see that one.
fn test_a_windows_prod_build_without_cc_is_not_a_tinyc_build() {
	$if !windows {
		return
	}
	with_clean_build_environment(fn () {
		facts := vtest_build_environment(@VEXEROOT, ['-prod']).facts
		assert 'prod' in facts, facts.str()
		assert 'tinyc' !in facts, facts.str()
	})
}

fn test_the_explicit_c_compiler_is_the_compiler_fact() {
	with_clean_build_environment(fn () {
		gcc := vtest_build_environment(@VEXEROOT, ['-cc', 'gcc']).facts
		assert 'gcc' in gcc, gcc.str()
		assert 'tinyc' !in gcc, gcc.str()
		clang := vtest_build_environment(@VEXEROOT, ['-cc', 'clang', '-prod']).facts
		assert 'clang' in clang, clang.str()
		assert 'gcc' !in clang, clang.str()
		assert 'prod' in clang, clang.str()
	})
}

fn test_the_bundled_tcc_is_the_tinyc_fact() {
	bundled_tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	if !os.is_file(bundled_tcc) {
		eprintln('> skipping: no bundled tcc at ${bundled_tcc}')
		return
	}
	with_clean_build_environment(fn [bundled_tcc] () {
		facts := vtest_build_environment(@VEXEROOT, ['-cc', bundled_tcc]).facts
		assert 'tinyc' in facts, facts.str()
		assert 'gcc' !in facts, facts.str()
	})
}

fn test_user_defines_are_recorded_by_name() {
	with_clean_build_environment(fn () {
		defines := vtest_build_environment(@VEXEROOT, ['-d', 'foo', '-dbar', '-define', 'baz=1',
			'-d', 'foo']).defines
		for name in ['foo', 'bar', 'baz'] {
			assert name in defines, defines.str()
		}
		assert 'baz=1' !in defines, defines.str()
		assert defines.filter(it == 'foo').len == 1, defines.str()
	})
}

fn test_precise_gc_records_platform_compiler_facts() {
	with_clean_build_environment(fn () {
		facts := vtest_build_environment(@VEXEROOT, ['-d', 'no_gc_thread_local_alloc']).facts
		assert 'tinyc' !in facts, facts.str()
		assert 'gcc' in facts || 'clang' in facts, facts.str()
	})
}

fn test_disabled_precise_gc_keeps_default_compiler_facts() {
	with_clean_build_environment(fn () {
		for base in [['-gc', 'none'], ['-cross']] {
			ordinary := vtest_build_environment(@VEXEROOT, base).facts
			mut precise_args := base.clone()
			precise_args << ['-d', 'no_gc_thread_local_alloc']
			assert vtest_build_environment(@VEXEROOT, precise_args).facts == ordinary
		}
		ordinary := vtest_build_environment(@VEXEROOT, []).facts
		assert vtest_build_environment(@VEXEROOT, ['-d', 'no_gc_thread_local_alloc=']).facts == ordinary
	})
}

fn test_options_starting_with_d_are_not_defines() {
	with_clean_build_environment(fn () {
		defines := vtest_build_environment(@VEXEROOT, ['-dump-c-flags', 'flags.txt', '-dump-files',
			'files.txt', '-d', 'kept']).defines
		assert 'kept' in defines, defines.str()
		assert defines.filter(it.starts_with('ump')) == [], defines.str()
		assert 'flags.txt' !in defines, defines.str()
	})
}

fn test_options_with_values_do_not_hide_later_options() {
	with_clean_build_environment(fn () {
		environment := vtest_build_environment(@VEXEROOT, ['-o', 'out', '-gc', 'boehm', '-cflags',
			'-DPROD', '-prod', '-d', 'kept'])
		assert 'prod' in environment.facts, environment.facts.str()
		assert 'kept' in environment.defines, environment.defines.str()
		assert 'PROD' !in environment.defines, environment.defines.str()
	})
}

fn test_custom_environment_facts_and_defines_are_kept() {
	with_clean_build_environment(fn () {
		os.setenv(facts_env_name, 'custom_lane,${pref.host_target().os}', true)
		os.setenv(defines_env_name, 'lane_define', true)
		environment := vtest_build_environment(@VEXEROOT, ['-d', 'lane_define'])
		assert 'custom_lane' in environment.facts, environment.facts.str()
		assert environment.facts.filter(it == pref.host_target().os).len == 1, environment.facts.str()
		assert environment.defines.filter(it == 'lane_define').len == 1, environment.defines.str()
	})
}

fn test_prod_build_facts_distinguish_implicit_and_explicit_tcc() {
	bundled_tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	if !v3_usable_tcc_compiler(bundled_tcc, @VEXEROOT) {
		eprintln('> skipping: no usable bundled tcc at ${bundled_tcc}')
		return
	}
	with_clean_build_environment(fn [bundled_tcc] () {
		for args in [['-prod'], ['-prod', '-cg'], ['-cg', '-prod'], ['-prod', '-parallel-cc']] {
			implicit := vtest_build_environment(@VEXEROOT, args).facts
			assert 'prod' in implicit, implicit.str()
			assert 'tinyc' !in implicit, '${args}: ${implicit}'
			mut explicit_args := args.clone()
			explicit_args << ['-cc', bundled_tcc]
			explicit := vtest_build_environment(@VEXEROOT, explicit_args).facts
			assert 'prod' in explicit, explicit.str()
			assert 'tinyc' in explicit, '${explicit_args}: ${explicit}'
		}
	})
}

fn test_native_backend_and_freestanding_skip_gc_defines() {
	with_clean_build_environment(fn () {
		for args in [['-b', 'arm64'], ['-b', 'amd64'], ['-d', 'freestanding']] {
			environment := vtest_build_environment(@VEXEROOT, args)
			assert 'gcboehm' !in environment.defines, '${args}: ${environment.defines}'
			assert 'vgc' !in environment.defines, '${args}: ${environment.defines}'
		}
	})
}

fn test_syscall_runtime_only_collects_when_requested() {
	$if !linux || (!amd64 && !arm64) {
		return
	}
	with_clean_build_environment(fn () {
		for args in [['-syscalls'], ['-bare', '-gc', 'none'], ['-freestanding', '-gc', 'boehm']] {
			env := vtest_build_environment(@VEXEROOT, args)
			assert 'freestanding' in env.defines && 'gcboehm' !in env.defines, args.str()
			assert 'tinyc' !in env.facts, args.str()
		}
		env := vtest_build_environment(@VEXEROOT, ['-bare', '-shim-libc', '-gc', 'boehm'])
		for flag in ['syscalls', 'freestanding', 'no_system_libc', 'vlibc', 'gcboehm'] {
			assert flag in env.defines, env.defines.str()
		}
	})
}

fn test_native_backend_aliases_use_the_host_test_environment() {
	with_clean_build_environment(fn () {
		expected := vtest_build_environment(@VEXEROOT, ['-b', pref.host_arch()])
		for args in [['-native'], ['-b', 'native'], ['-backend', 'native'], ['-b=native'],
			['-backend=native']] {
			environment := vtest_build_environment(@VEXEROOT, args)
			assert environment.facts == expected.facts, args.str()
			assert environment.defines == expected.defines, args.str()
		}
	})
}
