import arrays.parallel
import os
import time
import v.cmdexec
import v.compiler_tests.driver_cli_fixture { assert_driver_cli_failure, build_driver_cli_v3, build_driver_cli_v_with_flags, collect_driver_process_result, driver_cli_compilers_dir, driver_cli_executable, driver_cli_module_cache_args, kept_c_files, run_driver_in_work_folder, run_driver_with_environment, run_driver_with_stdin_file }
import v.compiler_tests.driver_signals
import v.compiler_tests.module_cache_fixture { write_module_cache_file }
import v.pref
import v.util

// The checks of the driver's command line are split over driver_cli_test.v and
// driver_cli_build_test.v (see there).

const driver_cli_vlib_dir = os.dir(os.dir(os.dir(@FILE)))

fn testsuite_begin() {
	os.rmdir_all(driver_cli_compilers_dir()) or {}
}

fn testsuite_end() {
	os.rmdir_all(driver_cli_compilers_dir()) or {}
}

fn assert_driver_wasm_output(path string) {
	bytes := os.read_bytes(path) or { panic(err) }
	assert bytes.len > 8
	assert bytes[..4] == [u8(0), 0x61, 0x73, 0x6d]
}

fn test_driver_doc_detection_skips_all_option_values() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_doc_option_values_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	source := os.join_path(root, 'app.v')
	os.write_file(source, "fn main() { println('option-value-doc') }\n")!
	// Queue the independent builds together, each in its own working directory.
	options := ['-cov', '-coverage', '-file-list', '-dump-c-flags', '-generate-c-project', '-d',
		'-define', '-message-limit']
	for option in options {
		work_dir := os.join_path(root, option.trim_left('-'))
		os.mkdir_all(work_dir)!
		if option in ['-d', '-define', '-cov', '-coverage'] {
			os.cp(source, os.join_path(work_dir, 'app.v'))!
		}
	}
	file_list_case := os.join_path(root, 'file-list')
	os.mkdir_all(os.join_path(file_list_case, 'doc'))!
	os.write_file(os.join_path(file_list_case, 'doc', 'extra.v'), "module main\n\nfn doc_option_value() string { return 'option-value-doc' }\n")!
	file_list_main := os.join_path(file_list_case, 'main.v')
	os.write_file(file_list_main, 'module main\n\nfn main() { println(doc_option_value()) }\n')!

	results := parallel.amap(options, fn [v_bin, root, source, file_list_main] (option string) os.Result {
		work_dir := os.join_path(root, option.trim_left('-'))
		args := match option {
			'-generate-c-project' { [source] }
			'-file-list' { ['-o', 'out', file_list_main] }
			'-dump-c-flags', '-message-limit' { ['-o', os.join_path(work_dir, 'out'), source] }
			else { ['run', os.join_path(work_dir, 'app.v')] }
		}
		return run_driver_in_work_folder(v_bin, ['-silent', option, 'doc', ...args], work_dir)
	}, workers: 4)
	for i, result in results {
		option := options[i]
		// The numeric limit must consume `doc` as its value and reject it.
		if option == '-message-limit' {
			assert result.exit_code != 0, result.output
			assert result.output.contains('invalid message limit: doc'), result.output
			continue
		}
		assert result.exit_code == 0, '${option}: ${result.output}'
		work_dir := os.join_path(root, option.trim_left('-'))
		match option {
			'-generate-c-project' {
				assert os.is_file(os.join_path(work_dir, 'doc', 'app.c'))
			}
			'-file-list' {
				run := cmdexec.run(os.join_path(work_dir, 'out'), [])
				assert run.exit_code == 0, run.output
				assert run.output == 'option-value-doc\n', run.output
			}
			'-dump-c-flags' {
				assert os.is_file(driver_cli_executable(os.join_path(work_dir, 'out')))
				assert os.is_file(os.join_path(work_dir, 'doc'))
			}
			else {
				assert result.output == 'option-value-doc\n', result.output
			}
		}
	}
}

// Avoid linking unrelated runtime components in the cache fixtures.
fn cgen_cache_build_args(verbosity string) []string {
	return driver_cli_module_cache_args([verbosity, '-no-parallel', '-gc', 'none', '-d',
		'no_segfault_handler', '-d', 'no_backtrace'])
}

fn test_driver_no_skip_unused_bypasses_warm_cgen_cache() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_no_skip_unused_cache_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	source := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'cached/cached.v', 'module cached\n\npub fn value() int { return 40 }\n')
	write_module_cache_file(root, 'main.v', 'module main\n\nimport cached\n\nfn identity[T](value T) T { return value }\n\nfn unused_value() int { return 7 }\n\nfn main() { println(identity(cached.value() + 2)) }\n')
	mut environment := os.environ()
	environment['VTMP'] = os.join_path(root, 'vtmp')
	environment['V3CACHE'] = os.join_path(root, 'cache')

	build_args := cgen_cache_build_args('-v')
	cold_output := os.join_path(root, 'cold')
	cold := run_driver_with_environment(v_bin, [...build_args, '-o', cold_output, source], environment)
	assert cold.exit_code == 0, cold.output
	assert !cold.output.contains('(cached)'), cold.output

	warm_output := os.join_path(root, 'warm')
	warm := run_driver_with_environment(v_bin, [...build_args, '-o', warm_output, source], environment)
	assert warm.exit_code == 0, warm.output
	assert warm.output.contains('cgen (cached)'), warm.output

	// Let the executable build run alongside both batches of independent C outputs.
	no_skip_output := os.join_path(root, 'no_skip')
	executable_job := spawn run_driver_with_environment(v_bin, [...build_args, '-no-skip-unused',
		'-o', no_skip_output, source], environment)
	stripped_c_path := os.join_path(root, 'stripped.c')
	stripped_job := spawn run_driver_with_environment(v_bin, ['-no-parallel', '-b', 'c', '-o',
		stripped_c_path, source], environment)
	no_skip_c_path := os.join_path(root, 'unstripped.c')
	no_skip_job := spawn run_driver_with_environment(v_bin, ['-no-parallel', '-no-skip-unused',
		'-b', 'c', '-o', no_skip_c_path, source], environment)
	stripped_c := stripped_job.wait()
	no_skip_c := no_skip_job.wait()

	flag_sets := [['-skip-unused'], ['-skip-unused', '-no-skip-unused'],
		['-no-skip-unused', '-skip-unused']]
	mut builds := []thread os.Result{}
	mut outputs := []string{}
	for i, flags in flag_sets {
		output := os.join_path(root, 'obsolete_${i}.c')
		outputs << output
		mut args := flags.clone()
		args << ['-w', '-o', output, source]
		builds << spawn run_driver_with_environment(v_bin, args, environment)
	}
	results := builds.wait()
	no_skip := executable_job.wait()
	assert no_skip.exit_code == 0, no_skip.output
	assert !no_skip.output.contains('(cached)'), no_skip.output
	no_skip_run := cmdexec.run(no_skip_output, [])
	assert no_skip_run.exit_code == 0, no_skip_run.output
	assert no_skip_run.output == '42\n', no_skip_run.output

	assert stripped_c.exit_code == 0, stripped_c.output
	assert !os.read_file(stripped_c_path)!.contains('unused_value(')
	assert no_skip_c.exit_code == 0, no_skip_c.output
	assert os.read_file(no_skip_c_path)!.contains('unused_value(')

	for i, obsolete in results {
		assert obsolete.exit_code == 0, obsolete.output
		assert obsolete.output.contains('notice: `-skip-unused` is no longer needed'), obsolete.output
		assert os.read_file(outputs[i])!.contains('unused_value(') == ('-no-skip-unused' in flag_sets[i])
	}
}

fn test_driver_user_native_header_bypasses_cgen_cache() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_user_native_cache_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	mut environment := os.environ()
	environment['VTMP'] = os.join_path(root, 'vtmp')
	environment['V3CACHE'] = os.join_path(root, 'cache')
	environment['V3_CACHE_TRACE'] = '1'
	bypass := 'native C inputs require compilation without header inspection'

	// System headers are versioned with the platform and keep the cache.
	system_source := os.join_path(root, 'system.v')
	write_module_cache_file(root, 'system.v', 'module main\n\n#include <stddef.h>\n\nfn main() { println(42) }\n')

	// V cannot account for what a user header includes, so it is never cached.
	header := os.join_path(root, 'native.h')
	user_source := os.join_path(root, 'user.v')
	os.write_file(user_source, 'module main\n\n#include "@DIR/native.h"\n\nfn C.native_value() int\n\nfn main() { println(C.native_value() + 1) }\n')!

	// Keep each cache across attempts, isolated from the other build.
	mut system_environment := environment.clone()
	system_environment['VTMP'] = os.join_path(root, 'system_vtmp')
	system_environment['V3CACHE'] = os.join_path(root, 'system_cache')
	build_args := cgen_cache_build_args('-v')
	values := [41, 42]
	// Each cache needs two ordered builds, but neither cache depends on the other.
	system_job := spawn fn [root, v_bin, build_args, system_source, system_environment, values] () []os.Result {
		mut results := []os.Result{}
		for attempt in 0 .. values.len {
			output := os.join_path(root, 'system_${attempt}')
			results << run_driver_with_environment(v_bin, [...build_args, '-o', output, system_source], system_environment)
		}
		return results
	}()
	mut users := []os.Result{}
	for value in values {
		os.write_file(header, 'static inline int native_value(void) { return ${value}; }\n') or {
			system_job.wait()
			panic(err)
		}
		output := os.join_path(root, 'user_${value}')
		users << run_driver_with_environment(v_bin, [...build_args, '-o', output, user_source], environment)
	}
	systems := system_job.wait()
	for attempt, value in values {
		system := systems[attempt]
		assert system.exit_code == 0, system.output
		assert !system.output.contains(bypass), system.output
		assert attempt == 0 || system.output.contains('cgen (cached)'), system.output
		user := users[attempt]
		output := os.join_path(root, 'user_${value}')
		assert user.exit_code == 0, user.output
		assert user.output.contains(bypass), user.output
		assert !user.output.contains('(cached)'), user.output
		run := cmdexec.run(output, [])
		assert run.exit_code == 0, run.output
		assert run.output == '${value + 1}\n', run.output
	}
}

struct DriverDefineCase {
	output   string
	flags    []string
	expected string
}

fn check_driver_defines(v_bin string, source string, cases []DriverDefineCase) {
	builds := parallel.amap(cases, fn [v_bin, source] (variant DriverDefineCase) os.Result {
		return cmdexec.run(v_bin, [...variant.flags, '-o', variant.output, source])
	}, workers: 2)
	for i, variant in cases {
		compile := builds[i]
		assert compile.exit_code == 0, '${variant.flags}: ${compile.output}'
		run := cmdexec.run(variant.output, [])
		assert run.exit_code == 0, '${variant.flags}: ${run.output}'
		assert run.output == variant.expected, '${variant.flags}: ${run.output}'
	}
}

fn test_driver_valued_define_activates_optional_flag_and_source_suffix() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_valued_define_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	project := os.join_path(root, 'project')
	os.mkdir_all(project)!
	os.write_file(os.join_path(project, 'main.v'), "module main

fn main() {
	\$if feature ? {
		println('optional:on')
	} \$else {
		println('optional:off')
	}
	println(feature_source())
	println(\$d('feature', 'missing'))
}
")!
	os.write_file(os.join_path(project, 'source_d_feature.v'), "module main

fn feature_source() string {
	return 'source:on'
}
")!
	os.write_file(os.join_path(project, 'source_notd_feature.v'), "module main

fn feature_source() string {
	return 'source:off'
}
")!
	expected := 'optional:on\nsource:on\nenabled\n'
	check_driver_defines(v_bin, project, [
		DriverDefineCase{os.join_path(root, 'app_d'), ['-nocache', '-d', 'feature=enabled'], expected},
		DriverDefineCase{os.join_path(root, 'app_define'), ['-nocache', '-define', 'feature=enabled'], expected},
	])
}

fn test_driver_explicit_silent_define_is_distinct_from_internal_quiet_mode() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_silent_define_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	source := os.join_path(root, 'main.v')
	os.write_file(source, "@[if silent ?]\nfn print_silent_attribute() {\n\tprintln('attribute silent')\n}\n\nfn main() {\n\t\$if silent ? {\n\t\tprintln('silent')\n\t} \$else {\n\t\tprintln('not silent')\n\t}\n\tprint_silent_attribute()\n}\n")!

	check_driver_defines(v_bin, source, [
		DriverDefineCase{os.join_path(root, 'silent'), ['-silent'], 'silent\nattribute silent\n'},
		DriverDefineCase{os.join_path(root, 'macos-v3-internal-quiet'), ['-macos-v3-internal-quiet'], 'not silent\n'},
	])
}

fn test_driver_compiles_inline_assembly() {
	$if amd64 || arm64 {
		root := os.join_path(os.vtmp_dir(), 'v_driver_inline_asm_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root) or { panic(err) }
		defer {
			os.rmdir_all(root) or {}
		}
		v_bin := build_driver_cli_v3()
		source := os.join_path(root, 'inline_asm.v')
		arch := pref.host_arch()
		os.write_file(source, 'fn main() {
	asm ${arch} {
		nop
	}
}
')!
		output := os.join_path(root, 'inline_asm_program')
		result := cmdexec.run(v_bin, ['-silent', '-no-parallel', '-o', output, source])
		assert result.exit_code == 0, result.output
		run := cmdexec.run(output, [])
		assert run.exit_code == 0, run.output
	}
}

fn test_linux_pool_limit_stays_out_of_run_environment() {
	$if linux {
		root := os.join_path(os.vtmp_dir(), 'v_driver_pool_environment_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root) or { panic(err) }
		defer {
			os.rmdir_all(root) or {}
		}
		// The limit applies to a compiler with an arena, which every build of it has by default.
		v_bin := build_driver_cli_v3()
		source := os.join_path(root, 'pool_environment.v')
		os.write_file(source, "import os

const compile_pool_limit = \$env('V3_INTERNAL_POOL_SIZE_LIMIT')

fn main() {
	println(compile_pool_limit + '|' + os.getenv('V3_INTERNAL_POOL_SIZE_LIMIT'))
}
")!
		mut environment := os.environ()
		environment.delete('V3_INTERNAL_POOL_SIZE_LIMIT')
		environment['VJOBS'] = '8'
		run := run_driver_with_environment(v_bin, ['-nocache', '-no-memory-limit', '-v', 'run',
			source], environment)
		assert run.exit_code == 0, run.output
		assert run.output.split_into_lines().any(it == '|'), run.output
		assert run.output.contains('persistent worker threads    3 threads'), run.output
	}
}

fn test_driver_compiles_chained_generic_calls() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_generic_chain_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	source := os.join_path(root, 'generic_fn_call.v')
	os.write_file(source, 'struct Opt[T] {
	val T
	some bool
}

fn some[T](val T) Opt[T] {
	return Opt[T]{
		val: val
		some: true
	}
}

fn (f Opt[T]) map[U](op fn (T) U) Opt[U] {
	if f.some {
		return some[U](op(f.val))
	}
	return Opt[U]{}
}

fn main() {
	result := some("hello").map(|s| s.len)
	assert result.some && result.val == 5
}
')!
	output := os.join_path(root, 'generic_fn_call')
	result := cmdexec.run(v_bin, ['-silent', '-no-parallel', '-nocache', '-no-memory-limit', '-o',
		output, source])
	assert result.exit_code == 0, result.output
	run := cmdexec.run(output, [])
	assert run.exit_code == 0, run.output

	nonzero_source := os.join_path(root, 'nonzero_run.v')
	os.write_file(nonzero_source, 'fn main() {
	exit(23)
}
')!
	nonzero_run := cmdexec.run(v_bin, ['-silent', '-no-parallel', '-nocache', '-no-memory-limit',
		'run', nonzero_source])
	assert nonzero_run.exit_code == 23, nonzero_run.output
}

fn test_driver_reports_c_compilation_errors_directly() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_c_error_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	source := os.join_path(root, 'missing_symbol.c.v')
	os.write_file(source, 'fn C.v_missing_symbol()

fn main() {
	C.v_missing_symbol()
}
')!
	compiler := $if windows { 'gcc' } $else { 'cc' }
	result := cmdexec.run(v_bin, ['-silent', '-no-parallel', '-nocache', '-gc', 'none',
		'-no-memory-limit', '-cc', compiler, source])
	assert result.exit_code != 0, result.output
	assert result.output.contains('C compilation'), result.output
	assert result.output.contains('v_missing_symbol'), result.output
}

fn test_driver_cg_selects_debug_module_files() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_cg_debug_files_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	project := os.join_path(root, 'project')
	variant_dir := os.join_path(project, 'variant')
	os.mkdir_all(variant_dir) or { panic(err) }
	os.write_file(os.join_path(project, 'v.mod'), "Module {
	name: 'debug_file_selection'
}
")!
	os.write_file(os.join_path(project, 'main.v'), 'module main

import variant

fn main() {
	println(variant.selected())
}
')!
	os.write_file(os.join_path(variant_dir, 'variant_d_debug.v'), "module variant

pub fn selected() string {
	return 'debug'
}
")!
	os.write_file(os.join_path(variant_dir, 'variant_notd_debug.v'), "module variant

pub fn selected() string {
	return 'release'
}
")!
	output := os.join_path(root, 'debug_file_selection')
	compile := cmdexec.run(v_bin, ['-silent', '-no-parallel', '-no-memory-limit', '-cg', '-gc',
		'none', '-d', 'no_segfault_handler', '-d', 'no_backtrace', '-o', output, project])
	assert compile.exit_code == 0, compile.output
	run := cmdexec.run(output, [])
	assert run.exit_code == 0, run.output
	assert run.output == 'debug\n', run.output
}

fn test_driver_propagates_default_compiler_and_hash_pseudos() {
	$if macos {
		root := os.join_path(os.vtmp_dir(), 'v_driver_compiler_hashes_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root) or { panic(err) }
		defer {
			os.rmdir_all(root) or {}
		}
		v_bin := build_driver_cli_v3()
		project := os.join_path(root, 'project')
		module_dir := os.join_path(project, 'compilerinfo')
		os.mkdir_all(module_dir) or { panic(err) }
		os.write_file(os.join_path(project, 'v.mod'), "Module {
	name: 'compiler_hash_selection'
}
")!
		// Query libc directly so the fixture can check for absent variables without importing os.
		os.write_file(os.join_path(project, 'main.c.v'), 'module main

import compilerinfo
fn C.getenv(const_name &char) &char

fn main() {
	println(compilerinfo.values().join("|"))
	println(isnil(C.getenv(c"V_MACOS_V3_VHASH")))
	println(isnil(C.getenv(c"V_MACOS_V3_VCURRENT_HASH")))
}
')!
		os.write_file(os.join_path(module_dir, 'compilerinfo.v'), 'module compilerinfo

pub fn values() []string {
	mut rows := []string{}
	$if clang {
		rows << "clang"
	} $else $if gcc {
		rows << "gcc"
	} $else {
		rows << "other"
	}
	rows << @CCOMPILER
	rows << @VHASH
	rows << @VCURRENTHASH
	$if @VHASH == "delegated-build-hash" && @VCURRENTHASH == "delegated-current-hash" {
		rows << "hash-condition"
	}
	return rows
}
')!
		output := os.join_path(root, 'compiler_hash_selection')
		mut environment := os.environ()
		environment['V_MACOS_V3_VHASH'] = 'delegated-build-hash'
		environment['V_MACOS_V3_VCURRENT_HASH'] = 'delegated-current-hash'
		environment['V3CACHE'] = os.join_path(root, 'cache')
		// Overlap the isolated self-build with the cold ordinary build.
		mut second_environment := environment.clone()
		second_environment['V_MACOS_V3_VHASH'] = 'second-build-hash'
		second_environment['V_MACOS_V3_VCURRENT_HASH'] = 'second-current-hash'
		mut self_environment := second_environment.clone()
		self_environment['V3CACHE'] = os.join_path(root, 'self_cache')
		self_output := os.join_path(root, 'compiler_hash_selection_self')
		self_build := spawn run_driver_with_environment(v_bin, ['-silent', '-no-parallel',
			'-no-memory-limit', '-building-v', '-cc', 'clang', '-o', self_output, project], self_environment)

		// Pin the C compiler: the point here is that the selection reaches `$if clang`
		// and `@CCOMPILER`, not which compiler the driver would pick by default (on
		// macOS a non-prod build defaults to the bundled TCC).
		compile := run_driver_with_environment(v_bin, ['-silent', '-no-parallel', '-no-memory-limit',
			'-cc', 'clang', '-o', output, 'run', project], environment)
		self_compile := self_build.wait()
		assert compile.exit_code == 0, compile.output
		assert compile.output == 'clang|clang|delegated-build-hash|delegated-current-hash|hash-condition\ntrue\ntrue\n', compile.output

		run := cmdexec.run(output, [])
		assert run.exit_code == 0, run.output
		assert run.output == 'clang|clang|delegated-build-hash|delegated-current-hash|hash-condition\ntrue\ntrue\n', run.output

		second_output := os.join_path(root, 'compiler_hash_selection_second')
		second_compile := run_driver_with_environment(v_bin, ['-silent', '-no-parallel',
			'-no-memory-limit', '-cc', 'clang', '-o', second_output, project], second_environment)
		assert second_compile.exit_code == 0, second_compile.output
		second_run := cmdexec.run(second_output, [])
		assert second_run.exit_code == 0, second_run.output
		assert second_run.output == 'clang|clang|second-build-hash|second-current-hash\ntrue\ntrue\n', second_run.output

		assert self_compile.exit_code == 0, self_compile.output
		self_run := cmdexec.run(self_output, [])
		assert self_run.exit_code == 0, self_run.output
		checkout_hash := util.githash(@VMODROOT)!
		assert self_run.output == 'clang|clang|second-build-hash|${checkout_hash}\ntrue\ntrue\n', self_run.output
	}
}

fn test_driver_preserves_macos_launcher_caller_environment() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_caller_environment_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	source := os.join_path(root, 'caller_environment.c.v')
	os.write_file(source, "fn C.getenv(const_name &char) &char

const compile_vexe = \$env('VEXE')
const compile_vchild = \$env('VCHILD')
const compile_private = \$env('V_MACOS_V3_CALLER_VEXE')
const compile_crun_identity = \$env('V3_CRUN_BUILD_IDENTITY')
const compile_internal_restart = \$env('V3_INTERNAL_RESTART')

fn env_value(name &char) string {
	value := C.getenv(name)
	if isnil(value) {
		return '<unset>'
	}
	// Copy the NUL-terminated value before the next getenv call.
	return unsafe { cstring_to_vstring(value) }
}

fn main() {
	println('compile:' + compile_vexe + '|' + compile_vchild)
	println('runtime:' + env_value(c'VEXE') + '|' + env_value(c'VCHILD'))
	println('private:' + compile_private + '|' + env_value(c'V_MACOS_V3_CALLER_VEXE') + '|' +
		env_value(c'V_MACOS_V3_CALLER_VCHILD'))
	println('crun-private:' + compile_crun_identity + '|' + compile_internal_restart + '|' +
		env_value(c'V3_CRUN_BUILD_IDENTITY') + '|' + env_value(c'V3_INTERNAL_RESTART'))
}
")!
	cache_dir := os.join_path(root, 'cache')
	mut unset_environment := os.environ()
	unset_environment['VEXE'] = @VEXE
	unset_environment['VCHILD'] = 'true'
	unset_environment['V_MACOS_V3_CALLER_VEXE'] = ''
	unset_environment['V_MACOS_V3_CALLER_VEXE_PRESENT'] = '0'
	unset_environment['V_MACOS_V3_CALLER_VCHILD'] = ''
	unset_environment['V_MACOS_V3_CALLER_VCHILD_PRESENT'] = '0'
	unset_environment['V3_CRUN_BUILD_IDENTITY'] = 'private-crun-identity'
	unset_environment['V3_INTERNAL_RESTART'] = '1'
	unset_environment['V3CACHE'] = cache_dir
	unset_output := os.join_path(root, 'caller_unset')
	unset_run := run_driver_with_environment(v_bin, ['-silent', '-no-parallel', '-no-memory-limit',
		'-o', unset_output, 'run', source], unset_environment)
	assert unset_run.exit_code == 0, unset_run.output
	assert unset_run.output == 'compile:|\nruntime:<unset>|<unset>\nprivate:|<unset>|<unset>\ncrun-private:||<unset>|<unset>\n', unset_run.output

	mut set_environment := unset_environment.clone()
	set_environment['V_MACOS_V3_CALLER_VEXE'] = 'caller-vexe'
	set_environment['V_MACOS_V3_CALLER_VEXE_PRESENT'] = '1'
	set_environment['V_MACOS_V3_CALLER_VCHILD'] = 'caller-vchild'
	set_environment['V_MACOS_V3_CALLER_VCHILD_PRESENT'] = '1'
	set_output := os.join_path(root, 'caller_set')
	set_run := run_driver_with_environment(v_bin, ['-silent', '-no-parallel', '-no-memory-limit',
		'-o', set_output, 'run', source], set_environment)
	assert set_run.exit_code == 0, set_run.output
	assert set_run.output == 'compile:caller-vexe|caller-vchild\nruntime:caller-vexe|caller-vchild\nprivate:|<unset>|<unset>\ncrun-private:||<unset>|<unset>\n', set_run.output
}

fn test_driver_resolves_boolean_d_and_documented_pseudos() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_comptime_values_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	project := os.join_path(root, 'project')
	git_refs := os.join_path(project, '.git', 'refs', 'heads')
	os.mkdir_all(git_refs) or { panic(err) }
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'driver_comptime_values' }\n")!
	os.write_file(os.join_path(project, '.git', 'HEAD'), 'ref: refs/heads/main\n')!
	os.write_file(os.join_path(git_refs, 'main'), '0123456789abcdef0123456789abcdef01234567\n')!
	source := os.join_path(project, 'main.v')
	os.write_file(source, "module main

const enabled = \$d('feature', false)
const column = @COLUMN
const project_hash = @VMODHASH
const legacy_root_matches = @VROOT == @VEXEROOT
const column_condition = \$if @COLUMN != '' { true } \$else { false }
const hash_condition = \$if @VMODHASH == '0123456' { true } \$else { false }
const legacy_root_condition = \$if @VROOT == @VEXEROOT { true } \$else { false }

fn main() {
	println(enabled)
	println(column)
	println(project_hash)
	println(legacy_root_matches)
	println(column_condition)
	println(hash_condition)
	println(legacy_root_condition)
}
")!
	invalid_source := os.join_path(project, 'invalid_define.v')
	os.write_file(invalid_source, "module main

const value = \$d('feature', 1)

fn main() {
	println(value)
}
")!

	mut builds := []thread os.Result{}
	mut outputs := []string{}
	for i, define_args in [
		['-d', 'feature'],
		['-dfeature'],
	] {
		output := os.join_path(root, 'comptime_values_${i}')
		outputs << output
		builds << spawn cmdexec.run(v_bin, [...define_args, '-silent', '-no-parallel', '-o', output,
			source])
	}
	// Both spellings must see the original Git ref before it changes below.
	results := builds.wait()
	for i, compile in results {
		assert compile.exit_code == 0, compile.output
		run := cmdexec.run(outputs[i], [])
		assert run.exit_code == 0, run.output
		assert run.output == 'true\n16\n0123456\ntrue\ntrue\ntrue\ntrue\n', run.output
	}
	os.write_file(os.join_path(git_refs, 'main'), 'abcdef0123456789abcdef0123456789abcdef01\n')!
	updated_output := os.join_path(root, 'comptime_values_updated_hash')
	invalid_build := spawn cmdexec.run(v_bin, ['-d', 'feature', '-silent', '-no-parallel',
		invalid_source])
	updated_compile := cmdexec.run(v_bin, ['-d', 'feature', '-silent', '-no-parallel', '-o',
		updated_output, source])
	invalid := invalid_build.wait()
	assert updated_compile.exit_code == 0, updated_compile.output
	updated_run := cmdexec.run(updated_output, [])
	assert updated_run.exit_code == 0, updated_run.output
	assert updated_run.output == 'true\n16\nabcdef0\ntrue\ntrue\nfalse\ntrue\n', updated_run.output

	assert invalid.exit_code != 0, invalid.output
	assert invalid.output.contains('i64 literal expected, found "true"'), invalid.output
}

fn test_driver_finds_parent_vmod_and_git_from_relative_input() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_parent_vmod_${os.getpid()}')
	os.rmdir_all(root) or {}
	project := os.join_path(root, 'project')
	work_dir := os.join_path(project, 'nested')
	support_dir := os.join_path(project, 'support')
	git_refs := os.join_path(project, '.git', 'refs', 'heads')
	os.mkdir_all(work_dir) or { panic(err) }
	os.mkdir_all(support_dir) or { panic(err) }
	os.mkdir_all(git_refs) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'parent_vmod' }\n")!
	os.write_file(os.join_path(project, '.git', 'HEAD'), 'ref: refs/heads/main\n')!
	os.write_file(os.join_path(git_refs, 'main'), '0123456789abcdef0123456789abcdef01234567\n')!
	os.write_file(os.join_path(project, 'api.h'), '#ifndef V3_PARENT_VMOD_API_H\n#define V3_PARENT_VMOD_API_H\nstatic inline int parent_answer(void) { return 42; }\n#endif\n')!
	os.write_file(os.join_path(work_dir, 'main.c.v'), 'module main

import support

#flag -I @VMODROOT
#include "api.h"

fn C.parent_answer() int

fn main() {
	println(@VMODROOT)
	println(@VMODHASH)
	println(support.answer() + C.parent_answer())
}
')!
	os.write_file(os.join_path(support_dir, 'support.v'), 'module support

pub fn answer() int {
	return 42
}
')!
	output := os.join_path(root, 'parent_vmod')
	compile := cmdexec.run_in(v_bin, ['-silent', '-no-parallel', '-o', output, 'main.c.v'], work_dir)
	assert compile.exit_code == 0, compile.output
	run := cmdexec.run(output, [])
	assert run.exit_code == 0, run.output
	assert run.output == '${os.real_path(project)}\n0123456\n84\n', run.output
}

fn test_delegated_driver_preserves_invoking_vroot() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_invoking_vroot_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	other_checkout := os.join_path(root, 'other_checkout')
	os.mkdir_all(os.join_path(other_checkout, 'vlib', 'builtin')) or { panic(err) }
	source := os.join_path(other_checkout, 'main.v')
	os.write_file(source, 'module main

fn main() {
	println(@VEXEROOT)
	println(@VROOT)
	println(\$if @VROOT == @VEXEROOT { true } \$else { false })
}
')!
	output := os.join_path(root, 'invoking_vroot')
	mut environment := os.environ()
	environment['VEXE'] = @VEXE
	environment['V_MACOS_V3_CALLER_VEXE'] = ''
	environment['V_MACOS_V3_CALLER_VEXE_PRESENT'] = '0'
	environment['V_MACOS_V3_CALLER_VCHILD'] = ''
	environment['V_MACOS_V3_CALLER_VCHILD_PRESENT'] = '0'
	compile := run_driver_with_environment(v_bin, ['-nocache', '-silent', '-no-parallel', '-o',
		output, source], environment)
	assert compile.exit_code == 0, compile.output
	run := cmdexec.run(output, [])
	assert run.exit_code == 0, run.output
	invoking_root := os.real_path(os.dir(@VEXE))
	assert run.output == '${invoking_root}\n${invoking_root}\ntrue\n', run.output
}

fn test_driver_run_preserves_stdin() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_stdin_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	source := os.join_path(root, 'stdin_program.v')
	output := os.join_path(root, 'stdin_program')
	input_file := os.join_path(root, 'input.txt')
	os.write_file(source, "fn main() {
	mut line := []u8{}
	for {
		ch := input_character()
		if ch < 0 || ch == `\\n` {
			break
		}
		line << u8(ch)
	}
	println('read:' + line.bytestr())
}
")!
	os.write_file(input_file, 'from-stdin\n')!
	result := run_driver_with_stdin_file(v_bin, ['-o', output, 'run', source], input_file)
	assert result.exit_code == 0, result.output
	assert result.output.contains('read:from-stdin'), result.output
}

fn test_explicit_c_backend_retains_complete_cached_translation_unit() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_retained_c_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	module_dir := os.join_path(root, 'retainedmod')
	os.mkdir_all(module_dir) or { panic(err) }
	os.write_file(os.join_path(module_dir, 'retainedmod.v'), "module retainedmod\n\npub fn message() string {\n\treturn 'complete cached translation unit'\n}\n")!
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main\n\nimport retainedmod\n\nfn main() {\n\tprintln(retainedmod.message())\n}\n')!
	mut environment := os.environ()
	environment['V3CACHE'] = os.join_path(root, 'cache')
	mut retained_c := ''
	for build_name in ['cold', 'warm'] {
		output := os.join_path(root, build_name)
		// The retained C is linked by a plain `cc` below, without the runtime objects that V
		// links in itself (Boehm GC since 02ab53a091, the segfault handler since aae3f51f7d).
		// Disable TinyCC's backtracer for the same reason.
		compile := run_driver_with_environment(v_bin, ['-silent', '-no-parallel', '-gc', 'none',
			'-d', 'no_segfault_handler', '-d', 'no_backtrace', '-b', 'c', '-o', output, source], environment)
		assert compile.exit_code == 0, compile.output
		retained_c = output + '.c'
		assert os.is_file(retained_c)
	}
	retained_source := os.read_file(retained_c)!
	assert retained_source.contains('retainedmod__message'), retained_source
	assert retained_source.contains('complete cached translation unit'), retained_source
	$if !windows {
		rebuilt := os.join_path(root, 'rebuilt_from_retained_c')
		rebuild := cmdexec.run('cc', ['-std=gnu11', '-w', '-o', rebuilt, retained_c, '-lm'])
		assert rebuild.exit_code == 0, rebuild.output
		run := cmdexec.run(rebuilt, [])
		assert run.exit_code == 0, run.output
		assert run.output == 'complete cached translation unit\n', run.output
	}
}

fn test_cached_module_keeps_synthesized_default_clone_helper() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_driver_cached_default_clone_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	module_dir := os.join_path(root, 'cachedclone')
	os.mkdir_all(module_dir) or { panic(err) }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'cached_default_clone' }\n")!
	os.write_file(os.join_path(module_dir, 'cachedclone.v'), 'module cachedclone

pub struct Node {
pub:
	children []Node
}

pub fn (node Node) flatten() []Node {
	mut result := []Node{}
	for i in 0 .. node.children.len {
		result << node.children[i]
		result << node.children[i].flatten()
	}
	return result
}

pub fn marker() int {
	return 42
}
')!
	first_source := os.join_path(root, 'first.v')
	second_source := os.join_path(root, 'second.v')
	os.write_file(first_source, 'module main

import cachedclone

fn main() {
	println(cachedclone.marker())
}
')!
	os.write_file(second_source, 'module main

import cachedclone

fn main() {
	println(cachedclone.marker() + 1 - 1)
}
')!
	mut environment := os.environ()
	environment['V3CACHE'] = os.join_path(root, 'cache')
	build_args := cgen_cache_build_args('-silent')
	first_output := os.join_path(root, 'first')
	first := run_driver_with_environment(v_bin, [...build_args, '-skip-running', '-o', first_output,
		first_source], environment)
	assert first.exit_code == 0, first.output
	second_output := os.join_path(root, 'second')
	second := run_driver_with_environment(v_bin, [...build_args, '-skip-running', '-o', second_output,
		second_source], environment)
	assert second.exit_code == 0, second.output
	run := cmdexec.run(second_output, [])
	assert run.exit_code == 0, run.output
	assert run.output == '42\n', run.output
}

fn test_driver_accepts_dispatcher_arguments_and_runs_vsh_files() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_vsh_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	program := os.join_path(root, 'dispatcher_build.v')
	binary := os.join_path(root, 'dispatcher_build')
	os.write_file(program, "println('built')")!
	implicit_program := os.join_path(root, 'implicit_build.v')
	implicit_binary_base := os.join_path(root, 'implicit_build')
	mut implicit_binary := implicit_binary_base
	$if windows {
		implicit_binary += '.exe'
	}
	implicit_c := implicit_binary_base + '.c'
	os.write_file(implicit_program, "println('implicit')")!
	os.write_file(implicit_c, 'existing C source')!
	keep_c_dir := os.join_path(root, 'kept_c')
	os.mkdir(keep_c_dir)!
	mut keep_c_environment := os.environ()
	keep_c_environment['VTMP'] = keep_c_dir
	keep_c_module_dir := os.join_path(root, 'keepcmod')
	os.mkdir_all(keep_c_module_dir)!
	os.write_file(os.join_path(keep_c_module_dir, 'keepcmod.v'), "module keepcmod

pub fn message() string {
	return 'cached module code retained'
}
")!
	keep_c_module_program := os.join_path(root, 'keepc_modules.v')
	keep_c_module_binary := keep_c_module_program.all_before_last('.v')
	os.write_file(keep_c_module_program, 'import keepcmod

fn main() {
	println(keepcmod.message())
}
')!
	// Isolate retained C files so both -keepc builds can run together.
	module_tmp := os.join_path(root, 'kept_module_c')
	os.mkdir(module_tmp)!
	mut module_environment := keep_c_environment.clone()
	module_environment['VTMP'] = module_tmp
	module_environment['V3CACHE'] = os.join_path(root, 'keepc_cache')
	run_program := os.join_path(root, 'implicit_run.v')
	run_binary := run_program.all_before_last('.v')
	os.write_file(run_program, "println('ran once')")!

	// The isolated module build can overlap both builds of implicit_program.
	module_job := spawn run_driver_with_environment(v_bin, ['-silent', '-no-parallel', '-keepc',
		keep_c_module_program], module_environment)
	dispatcher_job := spawn cmdexec.run(v_bin, ['-silent', '-no-parallel', '-cstrict', '-skip-running',
		'build', '-o', binary, program])
	implicit_job := spawn cmdexec.run(v_bin, ['-silent', '-no-parallel', implicit_program])
	showcc_binary := os.join_path(root, 'showcc_build')
	showcc_build := cmdexec.run(v_bin, ['-silent', '-showcc', '-no-parallel', '-o', showcc_binary,
		implicit_program])
	build := dispatcher_job.wait()
	implicit_build := implicit_job.wait()
	// Check the implicit output before -keepc reuses its path.
	implicit_exists := os.is_file(implicit_binary)
	original_c := os.read_file(implicit_c) or {
		module_job.wait()
		panic(err)
	}
	keep_c_job := spawn run_driver_with_environment(v_bin, ['-silent', '-no-parallel', '-keepc',
		implicit_program], keep_c_environment)
	implicit_run := cmdexec.run(v_bin, ['-silent', '-no-parallel', 'run', run_program])
	keep_c_build := keep_c_job.wait()
	keep_c_module_build := module_job.wait()

	assert build.exit_code == 0, build.output
	assert !os.exists(binary + '.c')
	built := cmdexec.run(binary, [])
	assert built.exit_code == 0, built.output
	assert built.output == 'built\n', built.output
	assert implicit_build.exit_code == 0, implicit_build.output
	assert implicit_exists
	assert original_c == 'existing C source'
	assert showcc_build.exit_code == 0, showcc_build.output
	assert showcc_build.output.contains('  > '), showcc_build.output
	assert !showcc_build.output.contains('=== V compiler benchmark ==='), showcc_build.output
	assert !showcc_build.output.contains('MB RSS'), showcc_build.output
	assert keep_c_build.exit_code == 0, keep_c_build.output
	assert os.read_file(implicit_c)! == 'existing C source'
	kept_files := kept_c_files(keep_c_dir)
	assert kept_files.len == 1, kept_files.str()
	assert os.file_size(kept_files[0]) > 0
	assert os.file_name(kept_files[0]).starts_with('implicit_build.')
	assert keep_c_module_build.exit_code == 0, keep_c_module_build.output
	keep_c_module_run := cmdexec.run(keep_c_module_binary, [])
	assert keep_c_module_run.exit_code == 0, keep_c_module_run.output
	assert keep_c_module_run.output == 'cached module code retained\n', keep_c_module_run.output
	kept_module_files :=
		kept_c_files(module_tmp).filter(os.file_name(it).starts_with('keepc_modules.'))
	assert kept_module_files.len == 1, kept_module_files.str()
	kept_module_source := os.read_file(kept_module_files[0])!
	assert kept_module_source.contains('keepcmod__message'), kept_module_source
	assert kept_module_source.contains('cached module code retained'), kept_module_source
	assert implicit_run.exit_code == 0, implicit_run.output
	assert implicit_run.output == 'ran once\n', implicit_run.output
	assert !os.exists(run_binary + $if windows { '.exe' } $else { '' })
	assert !os.exists(run_binary + '.c')
	$if !windows {
		interrupted_program := os.join_path(root, 'interrupted_run.v')
		interrupted_binary := interrupted_program.all_before_last('.v')
		os.write_file(interrupted_program, "fn main() {
	println('interrupted_run_pid=' + v_getpid().str())
	flush_stdout()
	for {}
}
")!
		mut interrupted_run := os.new_process(v_bin)
		interrupted_run.use_pgroup = true
		interrupted_run.set_redirect_stdio_merged()
		interrupted_run.set_args(['-silent', '-no-parallel', 'run', interrupted_program])
		// A test runner started as a background job of a non-interactive shell
		// ignores SIGINT, and the driver keeps an inherited ignore for the program
		// it runs, as nohup expects, so the interrupt below would never reach it.
		// While SIGINT is caught here, the exec of the driver resets it to the
		// default.
		previous_int_handler := os.signal_opt(.int, fn (_ os.Signal) {})!
		interrupted_run.run()
		os.signal_opt(.int, previous_int_handler)!
		mut program_pid := 0
		mut startup := ''
		pid_wait := time.new_stopwatch()
		for pid_wait.elapsed() < 60 * time.second {
			chunk := interrupted_run.stdout_read()
			if chunk != '' {
				startup += chunk
				if startup.contains('interrupted_run_pid=') && startup.ends_with('\n') {
					program_pid = startup.after('interrupted_run_pid=').int()
					break
				}
			}
			if !interrupted_run.is_alive() {
				break
			}
			time.sleep(time.millisecond)
		}
		if program_pid <= 0 {
			if interrupted_run.is_alive() {
				interrupted_run.signal_pgkill()
			}
			interrupted_run.wait()
			run_error := interrupted_run.err + startup
			interrupted_run.close()
			assert false, 'interrupted run did not start: ${run_error}'
		}
		// Signal the group directly: external kill utilities parse negative IDs differently.
		driver_signals.interrupt_process_group(interrupted_run.pid) or {
			os.exec(['kill', '-KILL', '${program_pid}'])
			interrupted_run.signal_pgkill()
			interrupted_run.wait()
			interrupted_run.close()
			assert false, err.msg()
		}
		// The program runs in its own process group, so killing the group of the
		// driver does not stop it: kill it by its pid if the interrupt is lost.
		mut interrupted_stopped := false
		stop_wait := time.new_stopwatch()
		for stop_wait.elapsed() < 60 * time.second {
			if !interrupted_run.is_alive() {
				interrupted_stopped = true
				break
			}
			time.sleep(time.millisecond)
		}
		if !interrupted_stopped {
			os.exec(['kill', '-KILL', '${program_pid}'])
			interrupted_run.signal_pgkill()
			interrupted_run.wait()
			interrupted_run.close()
			assert false, 'the interrupted run did not stop within 60 seconds'
		}
		interrupted_run.wait()
		interrupted_exit_code := interrupted_run.code
		interrupted_run.close()
		assert interrupted_exit_code != 0
		assert !os.exists(interrupted_binary)
	}
	debug_define_program := os.join_path(root, 'debug_define.v')
	os.write_file(debug_define_program, '@[if debug]
fn enabled_by_define() {
	println("attribute debug")
}

fn main() {
	$if debug {
		println("comptime debug")
	}
	enabled_by_define()
}
')!
	crun_module_dir := os.join_path(root, 'crunmod')
	crun_module_file := os.join_path(crun_module_dir, 'crunmod.v')
	os.mkdir_all(crun_module_dir)!
	os.write_file(crun_module_file, "module crunmod

pub fn message() string {
	return 'cached module'
}
")!
	source := os.join_path(root, 'implicit_script.vsh')
	os.write_file(source, "import crunmod
import os

println(os.executable().ends_with('.vsh'))
println(crunmod.message())
println(os.args[1..].join('|'))
")!
	explicit_run_source := os.join_path(root, 'explicit_run_script.vsh')
	explicit_run_binary := driver_cli_executable(explicit_run_source.all_before_last('.vsh'))
	os.write_file(explicit_run_source, "println('explicit run')")!
	compile_only_source := os.join_path(root, 'compile_only.vsh')
	compile_only_binary := driver_cli_executable(compile_only_source.all_before_last('.vsh'))
	run_marker := os.join_path(root, 'compile_only_ran')
	os.write_file(compile_only_source, "import os

os.write_file('${run_marker}', 'ran')!
")!

	debug_job := spawn cmdexec.run(v_bin, ['-silent', '-no-parallel', '-d', 'debug', 'run',
		debug_define_program])
	explicit_job := spawn cmdexec.run(v_bin, ['-silent', '-no-parallel', 'run', explicit_run_source])
	skip_job := spawn cmdexec.run(v_bin, ['-silent', '-no-parallel', '-skip-running',
		compile_only_source])
	run := cmdexec.run(v_bin, ['-silent', '-no-parallel', source, 'one', '--two'])
	debug_define_run := debug_job.wait()
	explicit_run := explicit_job.wait()
	skip_run := skip_job.wait()

	assert debug_define_run.exit_code == 0, debug_define_run.output
	assert debug_define_run.output == 'attribute debug\n', debug_define_run.output
	assert explicit_run.exit_code == 0, explicit_run.output
	assert explicit_run.output == 'explicit run\n', explicit_run.output
	assert !os.exists(explicit_run_binary)
	assert skip_run.exit_code == 0, skip_run.output
	assert os.is_file(compile_only_binary)
	assert !os.exists(run_marker)
	os.rm(compile_only_binary)!

	assert run.exit_code == 0, run.output
	assert run.output == 'false\ncached module\none|--two\n', run.output
	script_binary := driver_cli_executable(source.all_before_last('.vsh'))
	assert os.is_file(script_binary)
	assert !os.exists(source.all_before_last('.vsh') + '.c')
	warm_cache_run := cmdexec.run(v_bin, ['-silent', '-no-parallel', source, 'warm'])
	assert warm_cache_run.exit_code == 0, warm_cache_run.output
	assert warm_cache_run.output == 'false\ncached module\nwarm\n', warm_cache_run.output
	// Reuse the earlier binary and preserve the script's timestamp so the cache
	// must detect the replacement by its contents.
	script_stamp := os.file_last_mod_unix(script_binary)
	os.mv(implicit_binary, script_binary)!
	os.utime(script_binary, script_stamp, script_stamp)!
	assert os.file_last_mod_unix(script_binary) == script_stamp
	other_run := cmdexec.run(script_binary, [])
	assert other_run.exit_code == 0, other_run.output
	assert other_run.output == 'implicit\n', other_run.output
	rebound_v_run := cmdexec.run(v_bin, ['-silent', '-no-parallel', source, 'after-replacement'])
	assert rebound_v_run.exit_code == 0, rebound_v_run.output
	assert rebound_v_run.output == 'false\ncached module\nafter-replacement\n', rebound_v_run.output
	cache_stamp := os.file_last_mod_unix(script_binary) + 3600
	os.utime(script_binary, cache_stamp, cache_stamp)!
	cached_run := cmdexec.run(v_bin, ['-silent', '-no-parallel', source, 'cached'])
	assert cached_run.exit_code == 0, cached_run.output
	assert cached_run.output == 'false\ncached module\ncached\n', cached_run.output
	assert os.file_last_mod_unix(script_binary) == cache_stamp
	os.write_file(crun_module_file, "module crunmod

pub fn message() string {
	return 'rebuilt module'
}
")!
	build_job := spawn cmdexec.run(v_bin, ['-silent', '-no-parallel', 'build', compile_only_source])
	rebuilt_run := cmdexec.run(v_bin, ['-silent', '-no-parallel', source, 'new'])
	build_script := build_job.wait()
	assert rebuilt_run.exit_code == 0, rebuilt_run.output
	assert rebuilt_run.output == 'false\nrebuilt module\nnew\n', rebuilt_run.output
	assert os.file_last_mod_unix(script_binary) != cache_stamp
	assert build_script.exit_code == 0, build_script.output
	assert os.is_file(compile_only_binary)
	assert !os.exists(run_marker)
}

fn test_driver_platform_pseudo_uses_selected_target_arch() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_platform_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	source := os.join_path(root, 'platform.v')
	os.write_file(source, "fn main() {
	platform := @PLATFORM
	println(platform)
	\$if @PLATFORM == 'amd64' {
		println('selected-amd64')
	} \$else \$if @PLATFORM == 'arm64' {
		println('selected-arm64')
	}
}
")!
	platforms := {
		'x86_64': 'amd64'
		'arm64':  'arm64'
	}
	targets := platforms.keys()
	results := parallel.amap(targets, fn [v_bin, root, source] (target_arch string) os.Result {
		output := os.join_path(root, 'platform_${target_arch}.c')
		return cmdexec.run(v_bin, ['-nocache', '-no-parallel', '-os', 'macos', '-arch', target_arch,
			'-o', output, source])
	}, workers: 2)
	for i, target_arch in targets {
		platform := platforms[target_arch]
		output := os.join_path(root, 'platform_${target_arch}.c')
		compile := results[i]
		assert compile.exit_code == 0, compile.output
		generated_c := os.read_file(output)!
		// String literals are declared with the `_SL(id, "text", len)` macro (f2b0baa611).
		assert generated_c.contains(', "${platform}", ${platform.len});'), generated_c
		assert generated_c.contains('selected-${platform}'), generated_c
		other_platform := if platform == 'amd64' { 'arm64' } else { 'amd64' }
		assert !generated_c.contains('selected-${other_platform}'), generated_c
	}
}

fn test_wasm_backend_defaults_target_unless_explicit() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_wasm_target_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	default_dir := os.join_path(root, 'default_target')
	os.mkdir_all(default_dir) or { panic(err) }
	os.write_file(os.join_path(default_dir, 'main.v'), 'module main

\$if wasm32 {
fn wasm_arch_selected() {}
}

fn main() {
	wasm_os_selected()
	wasm_arch_selected()
}
') or {
		panic(err)
	}
	os.write_file(os.join_path(default_dir, 'target_wasm32_emscripten.v'), 'module main\n\nfn wasm_os_selected() {}\n') or { panic(err) }
	default_output := os.join_path(root, 'default_target.wasm')
	// The launcher caches a compiler with WebAssembly support. A standalone
	// driver may lack the backend, and uncached launchers would build it twice.
	mut v_bin := if os.getenv('VTOOLS_NO_CACHE').trim_space().to_lower() in ['1', 'true', 'yes',
		'on']
		|| os.getenv('VFLAGS').trim_space() !in ['', '-gc none'] {
		build_driver_cli_v_with_flags(root, ['-compile-backend', 'wasm'])
	} else {
		@VEXE
	}
	default_args := ['-b', 'wasm', '-o', default_output, default_dir]
	mut default_compile := cmdexec.run(v_bin, default_args)
	if v_bin == @VEXE && default_compile.exit_code != 0
		&& default_compile.output.contains('WebAssembly support is not compiled into this executable') {
		v_bin = build_driver_cli_v_with_flags(root, ['-compile-backend', 'wasm'])
		default_compile = cmdexec.run(v_bin, default_args)
	}
	assert default_compile.exit_code == 0, default_compile.output
	assert_driver_wasm_output(default_output)

	host := pref.host_target()
	explicit_dir := os.join_path(root, 'explicit_target')
	os.mkdir_all(explicit_dir) or { panic(err) }
	os.write_file(os.join_path(explicit_dir, 'main.v'), 'module main\n\nfn main() { host_os_selected() }\n') or { panic(err) }
	os.write_file(os.join_path(explicit_dir, 'target_${host.os}.v'), 'module main\n\nfn host_os_selected() {}\n') or { panic(err) }
	explicit_output := os.join_path(root, 'explicit_target.wasm')
	explicit_compile := cmdexec.run(v_bin, ['-b', 'wasm', '-os', host.os, '-arch', host.arch, '-o',
		explicit_output, explicit_dir])
	assert explicit_compile.exit_code == 0, explicit_compile.output
	assert_driver_wasm_output(explicit_output)
}

fn test_driver_enforces_require_vprod_for_the_input_project() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_require_vprod_${os.getpid()}')
	src_dir := os.join_path(root, 'src')
	os.mkdir_all(src_dir)!
	defer {
		os.rmdir_all(root) or {}
	}
	manifest := os.join_path(root, 'v.mod')
	source := os.join_path(src_dir, 'main.v')
	os.write_file(source, 'fn main() {}\n')!
	os.write_file(manifest, 'Module { require_vprod: true }\n')!
	v_bin := build_driver_cli_v3()
	// The unit-test runner can supply an optimized driver to an unoptimized test.
	shared_prod := os.getenv('V3_TEST_PROD_COMPILER') == '1'
		&& v_bin == os.real_path(os.getenv('V3_TEST_UNIT_SHARED_V3'))
	vflags := cmdexec.split_args(os.getenv('VFLAGS'))!
	for args in [['-check', source], ['-prod', '-cc', 'clang', '-check', source],
		['-b', 'c', '-check', src_dir]] {
		if shared_prod || '-prod' in vflags {
			result := cmdexec.run(v_bin, args)
			assert result.exit_code == 0, result.output
		} else {
			assert_driver_cli_failure(v_bin, args, 'require_vprod requires a V compiler built with -prod')
		}
	}
	os.write_file(manifest, 'Module { require_vprod: false }\n')!
	result := cmdexec.run(v_bin, ['-check', source])
	assert result.exit_code == 0, result.output
}

fn test_driver_rejects_invalid_cli_and_parses_vmod_subdirs() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_cli_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	source := os.join_path(root, 'hello.v')
	os.write_file(source, "fn main() { message := 'ok'; println(message) }\n") or { panic(err) }

	internal_define_source := os.join_path(root, 'internal_define.v')
	os.write_file(internal_define_source, "fn main() {\n\tmessage := 'runtime'\n\tprintln(message)\n\t\$if v3_backend ? {\n\t\tprintln('v3_backend_leaked_to_user')\n\t} \$else {\n\t\tprintln('v3_backend_stays_internal')\n\t}\n}\n")!
	internal_define_c := os.join_path(root, 'internal_define.c')
	c_output := os.join_path(root, 'hello.c')
	c_build := spawn cmdexec.run(v_bin, ['-no-memory-limit', '-o', c_output, source])
	internal_define_build := spawn cmdexec.run(v_bin, ['-prealloc', '-o', internal_define_c,
		internal_define_source])
	verbose_output := os.join_path(root, 'hello_verbose.c')
	verbose_build := spawn cmdexec.run(v_bin, ['-nocache', '-v', '-o', verbose_output, source])
	path_output := os.join_path(root, 'hello_path')
	path_compile := cmdexec.run(v_bin, ['-path', '${driver_cli_vlib_dir}|@vlib|@vmodules', '-o',
		path_output, source])
	c_compile := c_build.wait()
	internal_define_compile := internal_define_build.wait()
	verbose_compile := verbose_build.wait()
	assert path_compile.exit_code == 0, path_compile.output
	mut expected_path_output := path_output
	$if windows {
		expected_path_output += '.exe'
	}
	assert os.is_file(expected_path_output)
	path_run := cmdexec.run(expected_path_output, [])
	assert path_run.exit_code == 0, path_run.output
	assert path_run.output == 'ok\n', path_run.output

	help := cmdexec.run(v_bin, ['--help'])
	assert help.exit_code == 0
	assert help.output.contains('-cc <compiler>')
	assert help.output.contains('-no-memory-limit             disable the 10176 MiB user-build memory safety limit')
	assert c_compile.exit_code == 0, c_compile.output
	assert !c_compile.output.contains('[ttime]'), c_compile.output
	assert c_compile.output == '', c_compile.output
	c_source := os.read_file(c_output)!
	assert c_source.len > 100
	// The Windows builtin includes <io.h> and <fcntl.h>, so C for Windows takes the system
	// libc preamble, which names the fixed-width types of <stdint.h> (see cgen `preamble`).
	assert c_source.contains($if windows { 'typedef int8_t i8;' } $else { 'typedef signed char i8;' })
	assert internal_define_compile.exit_code == 0, internal_define_compile.output
	internal_define_output := os.read_file(internal_define_c)!
	// builtin_init starts the arena under `prealloc && v3_backend`, except on Windows, whose
	// builtin_init does not: there the arena takes its first block on the first allocation.
	arena_start := $if windows { 'return prealloc_malloc(' } $else { 'prealloc_vinit();' }
	assert internal_define_output.contains(arena_start)
	assert internal_define_output.contains('v3_backend_stays_internal')
	assert !internal_define_output.contains('v3_backend_leaked_to_user')
	assert verbose_compile.exit_code == 0, verbose_compile.output
	assert verbose_compile.output.contains('[ttime]'), verbose_compile.output
	debug_source := os.join_path(root, 'debug_comptime.v')
	os.write_file(debug_source, "fn main() {\n\t\$if debug {\n\t\tprintln('debug')\n\t} \$else {\n\t\tprintln('release')\n\t}\n}\n") or {
		panic(err)
	}
	bits_source := os.join_path(root, 'bits_fallback.v')
	os.write_file(bits_source, 'import math.bits

fn main() {
	hi, lo := bits.mul_64(u64(0xffffffffffffffff), u64(2))
	println(hi.str() + ":" + lo.str())
}
') or {
		panic(err)
	}
	bits_output := os.join_path(root, 'bits_fallback')
	// These four builds have distinct outputs. Join them before checking results or reusing paths.
	release_output := os.join_path(root, 'debug_comptime_release')
	release_build := spawn cmdexec.run(v_bin, ['-o', release_output, debug_source])
	debug_output := os.join_path(root, 'debug_comptime_debug')
	debug_build := spawn cmdexec.run(v_bin, ['-g', '-o', debug_output, debug_source])
	wasm_c_output := os.join_path(root, 'hello_emscripten.c')
	wasm_build := spawn cmdexec.run(v_bin, ['-os', 'wasm32_emscripten', '-o', wasm_c_output, source])
	// Keep production optimization for mul_64 without linking unrelated runtime support.
	bits_compile := cmdexec.run(v_bin, ['-prod', '-gc', 'none', '-d', 'no_segfault_handler', '-d',
		'no_backtrace', '-o', bits_output, bits_source])
	release_compile := release_build.wait()
	debug_compile := debug_build.wait()
	wasm_compile := wasm_build.wait()
	assert release_compile.exit_code == 0, release_compile.output
	release_run := cmdexec.run(release_output, [])
	assert release_run.exit_code == 0, release_run.output
	assert release_run.output.trim_space() == 'release'
	assert debug_compile.exit_code == 0, debug_compile.output
	debug_run := cmdexec.run(debug_output, [])
	assert debug_run.exit_code == 0, debug_run.output
	assert debug_run.output.trim_space() == 'debug'
	assert wasm_compile.exit_code == 0, wasm_compile.output
	assert os.is_file(wasm_c_output)
	assert_driver_cli_failure(v_bin, ['-os', 'wasm32_emscripten', '-arch', 'arm64', '-o',
		wasm_c_output, source], 'target OS `wasm32_emscripten` requires architecture `wasm32`')
	assert bits_compile.exit_code == 0, bits_compile.output
	bits_run := cmdexec.run(bits_output, [])
	assert bits_run.exit_code == 0, bits_run.output
	assert bits_run.output.trim_space() == '1:18446744073709551614'

	file_list_dir := os.join_path(root, 'file_list_sources')
	file_list_nested_dir := os.join_path(file_list_dir, 'parts', 'nested')
	os.mkdir_all(file_list_nested_dir) or { panic(err) }
	os.write_file(os.join_path(file_list_dir, 'v.mod'), "Module {\n\tname: 'file_list_sources'\n\tsubdirs: ['parts']\n}\n") or { panic(err) }
	os.write_file(os.join_path(file_list_dir, 'root.v'), 'module main\n\nfn file_list_root_value() int { return 20 }\n') or { panic(err) }
	os.write_file(os.join_path(file_list_nested_dir, 'nested.v'), 'module main\n\nfn file_list_nested_value() int { return 22 }\n') or { panic(err) }
	file_list_main := os.join_path(root, 'file_list_main.v')
	os.write_file(file_list_main, 'module main\n\nfn main() { println(file_list_root_value() + file_list_nested_value()) }\n') or {
		panic(err)
	}
	// vab reads `-dump-c-flags` after a C object fails to build for a target the host lacks.
	broken_object_source := os.join_path(root, 'dump_broken.c')
	os.write_file(broken_object_source, '#include "dump_missing_header.h"\n')!
	dump_include_dir := os.join_path(root, 'dump inc')
	os.mkdir_all(dump_include_dir)!
	broken_main := os.join_path(root, 'dump_broken_main.v')
	os.write_file(broken_main, '#flag -DDUMP_PROBE_DEFINE\n#flag -I "${dump_include_dir}"\n#flag ${os.join_path(root, 'dump_broken.o')}\n\nfn main() {}\n')!
	dump_c_flags_file := os.join_path(root, 'dump.cflags')
	broken_output := os.join_path(root, 'dump_broken_output.c')
	compat_output := os.join_path(root, 'hello_compat')
	kept_before := kept_c_files(os.vtmp_dir())
	compat_build := spawn cmdexec.run(v_bin, ['-stats', '-show-timings', '-showcc', '-keepc', '-w',
		'-g', '-cflags', '-w', '-enable-globals', '-o', compat_output, source])
	broken_build := spawn cmdexec.run(v_bin, ['-nocache', '-dump-c-flags', dump_c_flags_file, '-o',
		broken_output, broken_main])
	// vab passes `-dump-modules <file>`; the value must not become a second input path.
	dump_modules_file := os.join_path(root, 'dump.modules')
	dump_defines_file := os.join_path(root, 'dump.defines')
	dump_build := spawn cmdexec.run(v_bin, ['-nocache', '-dump-modules', dump_modules_file,
		'-dump-defines', dump_defines_file, '-d', 'dump_probe', '-o', c_output, bits_source])
	file_list_output := os.join_path(root, 'file_list_output')
	file_list_compile := cmdexec.run(v_bin, ['-nocache', '-o', file_list_output, file_list_main,
		'-file-list', file_list_dir])
	dump_compile := dump_build.wait()
	compat_compile := compat_build.wait()
	broken_compile := broken_build.wait()

	assert compat_compile.exit_code == 0, compat_compile.output
	assert os.is_file(driver_cli_executable(compat_output))
	assert !os.exists(compat_output + '.c')
	new_kept_files := kept_c_files(os.vtmp_dir()).filter(it !in kept_before
		&& os.file_name(it).starts_with('hello_compat.'))
	assert new_kept_files.len == 1, new_kept_files.str()
	os.rm(new_kept_files[0])!

	assert file_list_compile.exit_code == 0, file_list_compile.output
	file_list_run := cmdexec.run(file_list_output, [])
	assert file_list_run.exit_code == 0, file_list_run.output
	assert file_list_run.output.trim_space() == '42'

	assert dump_compile.exit_code == 0, dump_compile.output
	dumped_modules := os.read_lines(dump_modules_file)!
	assert 'main' in dumped_modules, dumped_modules.str()
	assert 'builtin' in dumped_modules, dumped_modules.str()
	// vab looks up the full module names, like `sokol.sapp`.
	assert 'math.bits' in dumped_modules, dumped_modules.str()
	dumped_defines := os.read_lines(dump_defines_file)!
	assert 'system,${os.user_os()},true' in dumped_defines, dumped_defines.str()
	assert 'user,dump_probe,true' in dumped_defines, dumped_defines.str()

	assert broken_compile.exit_code != 0, broken_compile.output
	dumped_c_flags := os.read_lines(dump_c_flags_file)!
	assert '-DDUMP_PROBE_DEFINE' in dumped_c_flags, dumped_c_flags.str()
	// vab parses the dump line by line, so a value-taking flag keeps its value on its line.
	assert '-I "${dump_include_dir}"' in dumped_c_flags, dumped_c_flags.str()

	work_dir := os.join_path(root, 'work')
	project := os.join_path(root, 'project.with.dots')
	os.mkdir_all(os.join_path(project, 'one')) or { panic(err) }
	os.mkdir_all(os.join_path(project, 'two')) or { panic(err) }
	os.mkdir_all(work_dir) or { panic(err) }
	os.write_file(os.join_path(project, 'v.mod'), 'Module {\n' + "  name: 'driver_cli'\n" + "  description: 'subdirs: [wrong, value]'\n" + "  subdirs: ['one', 'two']\n" + '}\n') or {
		panic(err)
	}
	os.write_file(os.join_path(project, 'main.v'), 'module main

import collision

struct App {
	value int
	other string
}

fn main() {
	app := App{value: one()}
	println(app.value + collision.value())
}
') or {
		panic(err)
	}
	os.write_file(os.join_path(project, 'one', 'one.v'), 'module main\n\nfn one() int { return 40 }\n') or { panic(err) }
	os.write_file(os.join_path(project, 'two', 'two.v'), 'module main\n\nfn two() int { return 2 }\n') or { panic(err) }
	collision_dir := os.join_path(project, 'collision')
	os.mkdir_all(collision_dir) or { panic(err) }
	os.write_file(os.join_path(collision_dir, 'collision.v'), 'module collision

pub struct App {
pub:
	value int
}

pub fn value() int {
	return App{value: 2}.value
}
') or {
		panic(err)
	}

	// The failing compiler probes have separate outputs from the project build.
	false_exe := os.find_abs_path_of_executable('false') or { '' }
	mut cc_builds := []thread os.Result{}
	if false_exe != '' {
		// Exercise the final C compiler command without needing runtime objects
		// to be built by the deliberately failing compiler first.
		false_cc_source := os.join_path(root, 'false_cc.v')
		os.write_file(false_cc_source, "fn main() { println('ok') }\n")!
		cc_builds << spawn cmdexec.run(v_bin, ['-prod', '-no-prod-options', '-showcc', '-cc',
			false_exe, '-o', os.join_path(root, 'false_cc_custom_prod'), false_cc_source])
		cc_builds << spawn cmdexec.run(v_bin, ['-prod', '-showcc', '-cc', false_exe, '-o',
			os.join_path(root, 'false_cc'), false_cc_source])
	}
	project_build := spawn cmdexec.run_in(v_bin, [project], work_dir)

	// Check invalid options while the independent project and compiler probes build.
	assert_driver_cli_failure(v_bin, ['--bogus'], 'unknown option `--bogus`')
	assert_driver_cli_failure(v_bin, ['-o'], 'option `-o` requires a value')
	assert_driver_cli_failure(v_bin, ['-b', 'bogus', source], 'unknown backend `bogus`')
	assert_driver_cli_failure(v_bin, ['-b', 'ppc64le', source], 'unknown backend `ppc64le`')
	assert_driver_cli_failure(v_bin, ['-compile-backend', 'ppc64le', source],
		'unknown compile backend `ppc64le`')
	assert_driver_cli_failure(v_bin, ['-gc', 'bogus', source], 'unknown garbage collection mode `-gc bogus`')
	assert_driver_cli_failure(v_bin, ['-d', 'gcboehm', source], 'v3 programs must not use a garbage collector')
	assert_driver_cli_failure(v_bin, ['-dvgc', source], 'v3 programs must not use a garbage collector')
	assert_driver_cli_failure(v_bin, [source, source], 'multiple input paths are not supported')
	assert_driver_cli_failure(v_bin, ['-compile-backend', 'bogus', source], 'unknown compile backend `bogus`')
	assert_driver_cli_failure(v_bin, ['-target-libc-headers', '-os', 'cross', '-o', c_output, source], 'option `-target-libc-headers` does not support portable cross output')
	assert_driver_cli_failure(v_bin, ['-target-libc-headers', '-cross', '-o', c_output, source],
		'option `-target-libc-headers` does not support portable cross output')
	for backend in ['fastc', 'arm64', 'wasm', 'eval', 'js'] {
		assert_driver_cli_failure(v_bin, ['-b', backend, '-target-libc-headers', '-o', c_output,
			source], 'option `-target-libc-headers` requires the C backend')
	}

	compile := project_build.wait()
	if cc_builds.len > 0 {
		results := cc_builds.wait()
		custom_prod_result := results[0]
		cc_result := results[1]
		assert cc_result.exit_code != 0
		plain_command := cmdexec.display(false_exe, ['-std=gnu11'])
		feature_command := cmdexec.display(false_exe, ['-D_GNU_SOURCE', '-std=gnu11'])
		assert cc_result.output.contains(plain_command) || cc_result.output.contains(feature_command), cc_result.output
		assert cc_result.output.contains('-O3'), cc_result.output
		assert cc_result.output.contains('-flto'), cc_result.output
		assert !cc_result.output.contains('-O2'), cc_result.output
		assert custom_prod_result.exit_code != 0
		assert !custom_prod_result.output.contains('-O3'), custom_prod_result.output
		assert !custom_prod_result.output.contains('-flto'), custom_prod_result.output
	}

	assert compile.exit_code == 0, compile.output
	output := driver_cli_executable(os.join_path(project, 'project.with.dots'))
	assert os.exists(output)
	assert !os.exists(driver_cli_executable(os.join_path(work_dir, 'project.with.dots')))
	assert !os.exists(driver_cli_executable(os.join_path(work_dir, 'project')))
	run := cmdexec.run(output, [])
	assert run.exit_code == 0
	assert run.output.trim_space() == '42'
}

fn test_driver_cli_cross_refusal_matrix() {
	// P0 contract: every host x target combination has exactly one verdict:
	// native binary, C-output only, or refusal with a toolchain hint. This pins
	// the refusal side; the native side is covered by every other test here.
	root := os.join_path(os.vtmp_dir(), 'v_driver_refusal_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	source := os.join_path(root, 'hello.v')
	os.write_file(source, "fn main() { println('ok') }\n") or { panic(err) }
	output := os.join_path(root, 'hello_probe')
	// Unknown OS/arch never reach the backend: target validation fails first.
	assert_driver_cli_failure(v_bin, ['-o', output, '-os', 'bogus', source],
		'unsupported target OS `bogus`')
	assert_driver_cli_failure(v_bin, ['-o', output, '-arch', 'bogus', source],
		'unsupported target architecture `bogus`')
	native_os := os.user_os()
	// A binary for a foreign OS refuses with a toolchain hint. `freebsd` is
	// foreign on every host except native FreeBSD (a supported build platform
	// where host == target links successfully): there `openbsd` is foreign
	// instead. Unlike `-os windows`, neither hits the MinGW rewrite, and unlike
	// macos->linux neither is a supported cross, so both always reach the
	// refusal below.
	foreign_os := if native_os == 'freebsd' { 'openbsd' } else { 'freebsd' }
	assert_driver_cli_failure(v_bin, ['-o', output, '-os', foreign_os, source],
		'is not supported by the default C compiler')
	// Same OS, foreign arch refuses the same way: only the host pair links
	// (macOS is exempt: Apple dual-arch `-arch` pairs are supported).
	foreign_arch := if pref.host_arch() == 'arm64' { 'amd64' } else { 'arm64' }
	if native_os in ['windows', 'linux'] {
		assert_driver_cli_failure(v_bin, ['-o', output, '-os', native_os, '-arch', foreign_arch,
			source], 'is not supported by the default C compiler')
	}
	// C output has no link step, so it never hits the toolchain refusal: both
	// `-os cross` (portable snapshot) and a foreign `-os` emit C successfully.
	// The content assert proves user code was emitted, not just an empty file.
	targets := ['cross', foreign_os]
	builds := parallel.amap(targets, fn [v_bin, root, source] (target string) os.Result {
		c_output := os.join_path(root, 'hello_${target}.c')
		return cmdexec.run(v_bin, ['-o', c_output, '-os', target, source])
	}, workers: 2)
	for i, target in targets {
		c_output := os.join_path(root, 'hello_${target}.c')
		c_compile := builds[i]
		assert c_compile.exit_code == 0, c_compile.output
		assert os.is_file(c_output)
		assert os.read_file(c_output)!.contains('"ok"'), c_output
	}
}

struct OptLevelProbe {
	name     string
	extra    []string
	want     []string
	unwanted []string
}

fn test_driver_cli_opt_level_flags() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_opt_level_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	source := os.join_path(root, 'hello.v')
	os.write_file(source, "fn main() { println('ok') }\n") or { panic(err) }
	output := os.join_path(root, 'hello')
	// Two different levels cannot both apply, so the driver refuses with a
	// naming diagnostic instead of silently following "last wins". This fails
	// during argument parsing, before any compiler runs.
	assert_driver_cli_failure(v_bin, ['-O2', '-O3', '-o', output, source],
		'conflicting optimization levels')
	assert_driver_cli_failure(v_bin, ['-Os', '-O0', '-o', output, source],
		'conflicting optimization levels')
	assert_driver_cli_failure(v_bin, ['-prod', '-Oz', '-O1', '-o', output, source],
		'conflicting optimization levels')
	// A level smuggled through -cflags conflicts the same way: two levels
	// cannot both apply wherever they come from.
	assert_driver_cli_failure(v_bin, ['-O2', '-cflags', '-O3', '-o', output, source],
		'conflicting optimization levels')
	assert_driver_cli_failure(v_bin, ['-cflags', '-O3', '-O2', '-o', output, source],
		'conflicting optimization levels')
	if false_exe := os.find_abs_path_of_executable('false') {
		// Exercise the final C compiler command without needing runtime objects
		// to be built by the deliberately failing compiler first.
		probes := [
			// An explicit level travels verbatim and never enables LTO on its own.
			OptLevelProbe{'speed', ['-O2'], ['-O2'], ['-O3', '-flto']},
			OptLevelProbe{'size', ['-Os'], ['-Os'], ['-O3', '-flto']},
			// Repeating the same level is accepted.
			OptLevelProbe{'repeat', ['-O2', '-O2'], ['-O2'], ['-O3', '-flto']},
			// An explicit level replaces the production default but keeps LTO.
			OptLevelProbe{'prod', ['-prod', '-O1'], ['-O1', '-flto'], ['-O3', '-O2']},
			// -no-prod-options drops automatic flags but keeps the explicit level.
			OptLevelProbe{'explicit', ['-prod', '-no-prod-options', '-Oz'], ['-Oz'], ['-O3', '-flto']},
			// -no-lto drops only the automatic LTO: the -prod level stays.
			OptLevelProbe{'no_lto', ['-prod', '-no-lto'], ['-O3'], ['-flto']},
			// An explicit -O level composes with -no-lto: the level stays, LTO does not.
			OptLevelProbe{'no_lto_explicit', ['-prod', '-O2', '-no-lto'], ['-O2'], ['-O3', '-flto']},
			// An explicit -flto from -cflags still wins over -no-lto.
			OptLevelProbe{'no_lto_cflags', ['-prod', '-no-lto', '-cflags', '-flto'], ['-O3', '-flto'], []},
		]
		// The same level through -cflags agrees with the explicit one: a real
		// build succeeds. (showcc with a deliberately failing -cc cannot be
		// used here: runtime objects under novel user flags miss the object
		// cache and would be built with the failing compiler.)
		mut same_output := os.join_path(root, 'opt_same')
		$if windows {
			same_output += '.exe'
		}
		same_build := spawn cmdexec.run(v_bin, ['-O2', '-cflags', '-O2', '-o', same_output, source])
		// A CFLAGS-carried level composes the same way: differing refuses,
		// agreeing reaches the C command.
		mut cflags_conflict := os.environ()
		cflags_conflict['CFLAGS'] = '-O3'
		conflict := run_driver_with_environment(v_bin, ['-O1', '-o', os.join_path(root,
			'cflags_conflict'), source], cflags_conflict)
		mut cflags_same := os.environ()
		cflags_same['CFLAGS'] = '-O1'
		mut agreed_output := os.join_path(root, 'cflags_same')
		$if windows {
			agreed_output += '.exe'
		}
		agreed_build := spawn run_driver_with_environment(v_bin, ['-O1', '-o', agreed_output, source],
			cflags_same)
		// Leave two of the four worker slots for the executable builds above.
		results := parallel.amap(probes, fn [v_bin, false_exe, root, source] (probe OptLevelProbe) os.Result {
			target := os.join_path(root, 'opt_probe_' + probe.name)
			return cmdexec.run(v_bin, ['-showcc', '-cc', false_exe, '-o', target, ...probe.extra,
				source])
		}, workers: 2)
		same := same_build.wait()
		agreed := agreed_build.wait()
		for i, probe in probes {
			result := results[i]
			assert result.exit_code != 0
			// The C command itself must be on display: bare flag substrings
			// also match driver diagnostics, which prove nothing was compiled.
			plain_command := cmdexec.display(false_exe, ['-std=gnu11'])
			feature_command := cmdexec.display(false_exe, ['-D_GNU_SOURCE', '-std=gnu11'])
			assert result.output.contains(plain_command) || result.output.contains(feature_command), result.output
			for flag in probe.want {
				assert result.output.contains(flag), result.output
			}
			for flag in probe.unwanted {
				assert !result.output.contains(flag), result.output
			}
		}
		assert same.exit_code == 0, same.output
		assert os.is_file(same_output)
		same_run := cmdexec.run(same_output, [])
		assert same_run.exit_code == 0, same_run.output
		assert same_run.output.trim_space() == 'ok'
		assert conflict.exit_code != 0, conflict.output
		assert conflict.output.contains('conflicting optimization levels'), conflict.output
		assert conflict.output.contains('(from CFLAGS)'), conflict.output
		assert agreed.exit_code == 0, agreed.output
		agreed_run := cmdexec.run(agreed_output, [])
		assert agreed_run.exit_code == 0, agreed_run.output
		assert agreed_run.output.trim_space() == 'ok'
	}
}

fn test_driver_cli_opt_level_warmed_cache() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_driver_opt_warm_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	source := os.join_path(root, 'warm.v')
	// Print through a variable so the literal-only fast path cannot bypass the executable cache.
	write_module_cache_file(root, 'warm.v', 'fn main() { message := "3"\n\tprintln(message) }\n')
	cache := os.join_path(root, 'cache')
	tmp := os.join_path(root, 'tmp')
	os.mkdir_all(cache) or { panic(err) }
	os.mkdir_all(tmp) or { panic(err) }
	environment := {
		'VFLAGS':                           ''
		'VTMP':                             tmp
		'V3CACHE':                          cache
		'V3_DISABLE_UNCHANGED_BUILD_CACHE': '1'
		'V3_CACHE_TRACE':                   '1'
		'V_MACOS_V3_NO_FALLBACK':           '1'
	}
	build := fn (v_bin string, source string, output string, extra []string, environment map[string]string) os.Result {
		// Native runtime objects can require a separate manifest-building link.
		// Keep the first link eligible to publish the executable at each level.
		mut args := ['-gc', 'none', '-d', 'no_segfault_handler', '-d', 'no_backtrace']
		args << extra
		args << ['-o', output, source]
		return run_driver_with_environment(v_bin, args, environment)
	}
	output0 := os.join_path(root, 'opt_warm_0')
	output3 := os.join_path(root, 'opt_warm_3')
	first0 := build(v_bin, source, output0, ['-O0'], environment)
	assert first0.exit_code == 0, first0.output
	assert !first0.output.contains('V3 program executable restored'), first0.output
	second0 := build(v_bin, source, output0, ['-O0'], environment)
	assert second0.exit_code == 0, second0.output
	assert second0.output.contains('V3 program executable restored'), second0.output
	// A warmed -O0 executable must not satisfy an -O3 build: the level is
	// part of the executable identity, so this is a miss, not a restore.
	first3 := build(v_bin, source, output3, ['-O3'], environment)
	assert first3.exit_code == 0, first3.output
	assert !first3.output.contains('V3 program executable restored'), first3.output
	second3 := build(v_bin, source, output3, ['-O3'], environment)
	assert second3.exit_code == 0, second3.output
	assert second3.output.contains('V3 program executable restored'), second3.output
	for output in [output0, output3] {
		run := cmdexec.run(output, [])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '3', run.output
	}
}
