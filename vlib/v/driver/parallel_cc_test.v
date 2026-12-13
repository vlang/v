module driver

import os
import v.cmdexec
import v.pref

fn v3_parallel_cc_test_compiler() string {
	shared_v3 := os.getenv('V3_TEST_UNIT_SHARED_V3')
	if shared_v3.len > 0 {
		return shared_v3
	}
	return @VEXE
}

fn v3_parallel_cc_test_build(source string, output string, extra ...string) os.Result {
	mut flags := ['-parallel-cc', '-showcc']
	flags << extra
	return v3_parallel_cc_test_compile(source, output, ...flags)
}

fn v3_parallel_cc_test_compile(source string, output string, extra ...string) os.Result {
	mut flags := ['-cc', 'cc']
	$if linux {
		job := os.getenv('GITHUB_JOB')
		if job in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			flags << ['-gc', 'none']
			$if glibc ? {
				flags << '-glibc'
			}
		}
		if job == 'sanitize-address-clang-without-gc' {
			// These cold builds check C units and their runtime output.
			flags << ['-d', 'no_segfault_handler']
		}
	}
	flags << extra
	flags << ['-nocache', '-o', output, source]
	return cmdexec.run(v3_parallel_cc_test_compiler(), flags)
}

fn test_merge_v3_parallel_c_units_bounds_and_preserves_source() {
	parts := ['a', 'bb', 'ccc', 'dddd', 'eeeee', 'ffffff']
	merged := merge_v3_parallel_c_units(parts, 3)
	assert merged.len == 3
	assert merged.join('') == parts.join('')
	assert merge_v3_parallel_c_units(parts, 0) == parts
	assert merge_v3_parallel_c_units(parts[..2], 3) == parts[..2]
}

fn test_split_v3_parallel_c_source_uses_safe_unit_markers() {
	source := '#include <stdio.h>\n/* V3CACHE_BODY_BEGIN */\n\t/* V3PARALLEL_CC_UNIT */\n/* V3CACHE_MODULE first */\nvoid first(void) { puts("/* V3PARALLEL_CC_UNIT */"); }\n// /* V3PARALLEL_CC_UNIT */ inside a comment\n/* V3PARALLEL_CC_UNIT */\n/* V3CACHE_MODULE second */\nvoid second(void) {}\n/* V3CACHE_BODY_END */\n'
	prefix, units := split_v3_parallel_c_source(source, 8) or { panic(err) }
	assert prefix == '#include <stdio.h>\n'
	assert units.len == 2
	assert units[0].contains('void first(void) {')
	assert units[0].contains('puts("/* V3PARALLEL_CC_UNIT */")')
	assert units[0].contains('inside a comment')
	assert units[1].contains('void second(void) {}')
}

fn test_v3_parallel_c_cache_source_identity_tracks_generated_content() {
	cache_root := os.join_path(os.vtmp_dir(), 'parallel_cc_identity_test')
	body := 'void body(void) {}\n'
	first := v3_parallel_c_cached_source_path(cache_root, body, false)
	assert first == v3_parallel_c_cached_source_path(cache_root, body, false)
	assert first != v3_parallel_c_cached_source_path(cache_root, body + '// changed\n', false)
	assert first != v3_parallel_c_cached_source_path(cache_root, body, true)
}

fn test_v3_parallel_c_cached_unit_includes_stable_header_path() {
	header_path := '/cache/headers/shared.h'
	body := 'void body(void) {}\n'
	unit := v3_parallel_c_unit_source(header_path, body, false, false)
	assert unit.contains('#include "${header_path}"')
	assert unit.ends_with(body)
	owner := v3_parallel_c_unit_source(header_path, body, true, false)
	assert owner.contains('#define V_PARALLEL_CC_OUT_0 1')
	assert !owner.contains('#include "${header_path}"')
	assert !v3_parallel_c_unit_source('', body, false, false).contains('#include')
}

fn test_publish_v3_parallel_c_cache_object_copies_before_replacing() {
	root := os.join_path(os.vtmp_dir(), 'parallel_cc_publish_test_${os.getpid()}')
	os.rmdir_all(root) or {}
	build_dir := os.join_path_single(root, 'build')
	cache_dir := os.join_path_single(root, 'cache')
	os.mkdir_all(build_dir)!
	os.mkdir_all(cache_dir)!
	defer {
		os.rmdir_all(root) or {}
	}
	local_object := os.join_path_single(build_dir, 'unit.o')
	cache_object := os.join_path_single(cache_dir, 'cached.o')
	os.write_file(local_object, 'complete object')!
	os.write_file(cache_object, 'old object')!
	publish_v3_parallel_c_cache_object(local_object, cache_object)!
	assert os.read_file(cache_object)! == 'complete object'
	assert os.read_file(local_object)! == 'complete object'
	assert os.ls(cache_dir)! == ['cached.o']
}

fn test_v3_parallel_cc_compiles_and_runs_multiple_c_units() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v3_parallel_cc_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path_single(root, 'main.v')
		output := os.join_path_single(root, 'main')
		// The runtime headers shipped with V do not keep a program in one unit.
		os.write_file(source, 'fn twice(value int) int { return value * 2 }\nfn main() { println(twice(21)) }\n')!
		build := v3_parallel_cc_test_build(source, output)
		assert build.exit_code == 0, build.output
		assert build.output.contains('unit_0.c'), build.output
		assert build.output.contains('unit_1.c'), build.output
		assert !build.output.contains('warning: -parallel-cc'), build.output
		run_result := cmdexec.run(output, [])
		assert run_result.exit_code == 0, run_result.output
		assert run_result.output.trim_space() == '42'
	}
}

fn test_v3_parallel_cc_compiles_and_runs_a_split_c_fixture() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v3_parallel_cc_fixture_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path_single(root, 'main.c')
		build_dir := os.join_path_single(root, 'build')
		os.mkdir_all(build_dir)!
		output := os.join_path_single(root, 'main')
		// Keep this fixture independent of native includes in the V runtime.
		os.write_file(source, '#include <stdio.h>\nint value(void);\nint twice(int value);\n/* V3CACHE_BODY_BEGIN */\n/* V3PARALLEL_CC_UNIT */\nint value(void) { return 21; }\n/* V3PARALLEL_CC_UNIT */\nint twice(int value) { return value * 2; }\nint main(void) { printf("%d\\n", twice(value())); return 0; }\n/* V3CACHE_BODY_END */\n')!
		plan := V3CCompilerFlagPlan{
			before_inputs: ['-std=gnu11', '-fPIC']
		}
		mut stats := CObjectCacheStats{}
		build := compile_v3_parallel_c(source, 'cc', &plan, &plan, []string{}, []string{}, '',
			'', false, build_dir, output, false, false, 2, 2, false, false, pref.host_target(), @VEXEROOT, mut
			stats)
		assert build.exit_code == 0, build.output
		assert os.is_file(os.join_path(build_dir, 'unit_0.c'))
		assert os.is_file(os.join_path(build_dir, 'unit_1.c'))
		assert os.is_file(os.join_path(build_dir, 'unit_2.c'))
		run_result := cmdexec.run(output, [])
		assert run_result.exit_code == 0, run_result.output
		assert run_result.output.trim_space() == '42'
	}
}

fn test_v3_parallel_cc_falls_back_for_uninspected_insert() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v3_parallel_cc_insert_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path_single(root, 'main.v')
		header := os.join_path_single(root, 'implementation.h')
		output := os.join_path_single(root, 'main')
		os.write_file(header, 'int v3_parallel_implementation(void) { return 21; }\n')!
		os.write_file(source, '#insert "@DIR/implementation.h"\n\nfn C.v3_parallel_implementation() int\n\nfn twice(value int) int { return value * 2 }\nfn main() { println(twice(C.v3_parallel_implementation())) }\n')!
		build := v3_parallel_cc_test_build(source, output)
		assert build.exit_code == 0, build.output
		assert !build.output.contains('unit_0.c'), build.output
		assert build.output.contains('src.c'), build.output
		run_result := cmdexec.run(output, [])
		assert run_result.exit_code == 0, run_result.output
		assert run_result.output.trim_space() == '42'
	}
}

fn test_v3_parallel_cc_keeps_test_binaries_in_one_unit() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v3_parallel_cc_test_harness_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path_single(root, 'harness_test.v')
		output := os.join_path_single(root, 'harness')
		os.write_file(source, 'fn twice(value int) int { return value * 2 }\n\nfn test_twice() { assert twice(21) == 42 }\n')!
		// The harness counters `assert` writes are `static` definitions inside the
		// program body, so a split unit that only references them would not
		// compile. The build has to stay in one translation unit.
		build := v3_parallel_cc_test_build(source, output)
		assert build.exit_code == 0, build.output
		assert !build.output.contains('unit_1.c'), build.output
		run_result := cmdexec.run(output, [])
		assert run_result.exit_code == 0, run_result.output
	}
}

fn test_v3_parallel_cc_does_not_shadow_user_parallel_header() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v3_parallel_cc_header_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path_single(root, 'main.v')
		header := os.join_path_single(root, 'parallel.h')
		output := os.join_path_single(root, 'main')
		os.write_file(header, '#ifndef V3_USER_PARALLEL_H\n#define V3_USER_PARALLEL_H\nstatic inline int v3_user_parallel_header_value(void) { return 42; }\n#endif\n')!
		os.write_file(source, '#flag -I @DIR\n#include "parallel.h"\n\nfn C.v3_user_parallel_header_value() int\n\nfn main() { println(C.v3_user_parallel_header_value()) }\n')!
		build := v3_parallel_cc_test_build(source, output)
		assert build.exit_code == 0, build.output
		assert !build.output.contains('unit_0.c'), build.output
		assert build.output.contains('src.c'), build.output
		included_header := c_include_path(os.real_path(header))
		warning := 'warning: -parallel-cc is falling back to a single C compilation unit: native include "${included_header}" may contain shared state'
		assert build.output.split_into_lines().filter(it.starts_with('warning: -parallel-cc')) == [warning], build.output
		run_result := cmdexec.run(output, [])
		assert run_result.exit_code == 0, run_result.output
		assert run_result.output.trim_space() == '42'
		// The fallback is visible without -showcc, but -silent and ordinary builds
		// do not emit a parallel-compilation warning.
		for flags in [['-parallel-cc'], ['-parallel-cc', '-silent'], []string{}] {
			result := v3_parallel_cc_test_compile(source, output, ...flags)
			assert result.exit_code == 0, result.output
			if flags == ['-parallel-cc'] {
				assert result.output.split_into_lines().filter(it.starts_with('warning: -parallel-cc')) == [warning], result.output
			} else {
				assert !result.output.contains('warning: -parallel-cc'), result.output
			}
			run := cmdexec.run(output, [])
			assert run.exit_code == 0, run.output
			assert run.output.trim_space() == '42'
		}
	}
}

fn test_v3_parallel_cc_falls_back_for_native_static_state() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v3_parallel_cc_static_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path_single(root, 'main.v')
		header := os.join_path_single(root, 'state.h')
		output := os.join_path_single(root, 'main')
		os.write_file(header, 'static int v3_parallel_state;\nstatic inline int v3_parallel_next(void) { return ++v3_parallel_state; }\n')!
		os.write_file(source, '#flag -I @DIR\n#include "state.h"\n\nfn C.v3_parallel_next() int\n\nfn first() int { return C.v3_parallel_next() }\nfn second() int { return C.v3_parallel_next() }\nfn main() { println(first())\nprintln(second()) }\n')!
		build := v3_parallel_cc_test_build(source, output)
		assert build.exit_code == 0, build.output
		assert !build.output.contains('unit_0.c'), build.output
		assert build.output.contains('src.c'), build.output
		run_result := cmdexec.run(output, [])
		assert run_result.exit_code == 0, run_result.output
		assert run_result.output.trim_space() == '1\n2'
	}
}

fn test_v3_parallel_cc_falls_back_for_native_function_local_static_state() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v3_parallel_cc_local_static_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path_single(root, 'main.v')
		header := os.join_path_single(root, 'state.h')
		output := os.join_path_single(root, 'main')
		os.write_file(header, 'static inline int v3_parallel_local_next(void) {\n\tstatic int state;\n\treturn ++state;\n}\n')!
		os.write_file(source, '#flag -I @DIR\n#include "state.h"\n\nfn C.v3_parallel_local_next() int\n\nfn first() int { return C.v3_parallel_local_next() }\nfn second() int { return C.v3_parallel_local_next() }\nfn main() { println(first())\nprintln(second()) }\n')!
		build := v3_parallel_cc_test_build(source, output)
		assert build.exit_code == 0, build.output
		assert !build.output.contains('unit_0.c'), build.output
		assert build.output.contains('src.c'), build.output
		run_result := cmdexec.run(output, [])
		assert run_result.exit_code == 0, run_result.output
		assert run_result.output.trim_space() == '1\n2'
	}
}

fn test_v3_parallel_cc_falls_back_for_macro_generated_function_local_static_state() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v3_parallel_cc_macro_static_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path_single(root, 'main.v')
		header := os.join_path_single(root, 'state.h')
		output := os.join_path_single(root, 'main')
		os.write_file(header, '#define DEF(name) \\
	static inline int name(void) { \\
		static int state; \\
		return ++state; \\
	}
DEF(v3_parallel_macro_next)
')!
		os.write_file(source, '#flag -I @DIR\n#include "state.h"\n\nfn C.v3_parallel_macro_next() int\n\nfn first() int { return C.v3_parallel_macro_next() }\nfn second() int { return C.v3_parallel_macro_next() }\nfn main() { println(first())\nprintln(second()) }\n')!
		build := v3_parallel_cc_test_build(source, output)
		assert build.exit_code == 0, build.output
		assert !build.output.contains('unit_0.c'), build.output
		assert build.output.contains('src.c'), build.output
		run_result := cmdexec.run(output, [])
		assert run_result.exit_code == 0, run_result.output
		assert run_result.output.trim_space() == '1\n2'
	}
}

fn test_v3_parallel_cc_falls_back_for_coverage_and_profile_state() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v3_parallel_cc_instrumentation_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path_single(root, 'main.v')
		os.write_file(source, "println('42')\n")!
		for mode in ['coverage', 'profile'] {
			output := os.join_path_single(root, 'main_${mode}')
			state_path := os.join_path_single(root, mode)
			option := if mode == 'coverage' { '-coverage' } else { '-profile' }
			build := v3_parallel_cc_test_build(source, output, option, state_path)
			assert build.exit_code == 0, build.output
			assert !build.output.contains('unit_0.c'), build.output
			assert build.output.contains('src.c'), build.output
			run_result := cmdexec.run(output, [])
			assert run_result.exit_code == 0, run_result.output
			assert run_result.output.trim_space() == '42'
			if mode == 'coverage' {
				counter_files := os.walk_ext(state_path, '.csv')
				assert counter_files.len > 0, 'missing coverage counters in ${state_path}: ${os.walk_ext(root, '')}'
				counter_data := os.read_file(counter_files[0])!
				assert counter_data.split_into_lines().any(it.len > 0 && it[0].is_hex_digit())
			} else {
				assert os.is_file(state_path)
				assert os.file_size(state_path) > 0
			}
		}
	}
}
