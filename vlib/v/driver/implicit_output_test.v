module driver

import os
import time
import v.ansi
import v.cmdexec
import v.flat
import v.gen.c as cgen
import v.parser
import v.pref
import v.types

const implicit_output_source = "fn main() {\n\tprintln('IMPLICIT_OUTPUT_RAN')\n\texit(37)\n}\n"

fn implicit_output_test_root() !string {
	root := os.join_path(os.vtmp_dir(), 'v implicit output ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	return root
}

fn implicit_output_compile(args []string) os.Result {
	old_vflags := os.getenv_opt('VFLAGS')
	old_vosargs := os.getenv_opt('VOSARGS')
	os.unsetenv('VFLAGS')
	os.unsetenv('VOSARGS')
	defer {
		if value := old_vflags {
			os.setenv('VFLAGS', value, true)
		} else {
			os.unsetenv('VFLAGS')
		}
		if value := old_vosargs {
			os.setenv('VOSARGS', value, true)
		} else {
			os.unsetenv('VOSARGS')
		}
	}
	vexe := @VEXE
	// Use the host C compiler, not a bundled TinyCC or a compatibility retry.
	cc := $if windows { 'gcc' } $else { 'cc' }
	mut command := ['-no-retry-compilation', '-nocache', '-cc', cc]
	$if linux {
		job := os.getenv('GITHUB_JOB')
		if job in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			command << ['-gc', 'none']
			$if glibc ? {
				command << ['-d', 'glibc']
			}
		}
		if job == 'sanitize-address-clang-without-gc' {
			command << ['-d', 'no_segfault_handler']
		}
	}
	command << args
	return cmdexec.run_with_timeout(vexe, command, 120_000)
}

fn implicit_output_binary(source string) string {
	return source + '.out' + $if windows { '.exe' } $else { '' }
}

fn test_default_output_for_non_v_suffixes_is_distinct_from_source() {
	root := implicit_output_test_root()!
	old_directory := os.getwd()
	os.chdir(root)!
	defer {
		os.chdir(old_directory) or { panic(err) }
		os.rmdir_all(root) or { panic(err) }
	}
	for name in ['script', 'tmp.abcdef', '.hidden', 'input.txt', 'source.exe', 'café script'] {
		assert default_bin_file_for_input(name) == name + '.out'
		input := os.join_path('source directory', name)
		assert default_bin_file_for_input(input) == input + '.out'
	}
	assert default_bin_file_for_input('unsafe\tinput') == 'unsafe_input.out'
	assert default_bin_file_for_input('unsafe\x7finput.tmp') == 'unsafe_input.tmp.out'
	// Keep the established names for normal V files and backend suffixes.
	for suffix in ['.v', '.vv', '.vsh', '.c.v', '.js.v', '.wasm.v'] {
		assert default_bin_file_for_input('ordinary' + suffix) == 'ordinary'
	}
	for name in ['.v', '.vv', '.vsh'] {
		assert default_bin_file_for_input(name) == name + '.out'
	}
}

fn test_default_output_resolves_extensionless_sources_and_symlinks_safely() {
	root := implicit_output_test_root()!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	os.mkdir_all(os.join_path(root, 'sources'))!
	os.mkdir_all(os.join_path(root, 'links'))!
	for name in ['script', 'tmp.abcdef', '.hidden'] {
		source := os.join_path(root, 'sources', name)
		os.write_file(source, implicit_output_source)!
		expected := os.real_path(source) + '.out'
		assert default_bin_file_for_input(source) == expected
		$if !windows {
			// Even a .v link can resolve to a target with no V suffix.
			link := os.join_path(root, 'links', name + '.v')
			os.symlink(source, link)!
			assert default_bin_file_for_input(link) == expected
		}
		assert os.read_file(source)! == implicit_output_source
	}
	assert default_bin_file_for_input(root) == os.join_path_single(os.real_path(root), os.file_name(root))
}

fn test_default_output_for_project_directory_avoids_child_directory_collision() {
	root := implicit_output_test_root()!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	project_dir := os.join_path(root, 'foo')
	child_dir := os.join_path(project_dir, 'foo')
	os.mkdir_all(child_dir)!
	real_project_dir := os.real_path(project_dir)
	os.write_file(os.join_path(child_dir, 'foo.v'), 'module foo\n')!

	expected := os.join_path(real_project_dir, 'foo.out')
	base := default_bin_file_for_input(project_dir)
	assert project_executable_path(base, 'linux') == expected
	assert project_executable_path(base + '.exe', 'windows') == base + '.exe'
	os.mkdir_all(base + '.exe')!
	assert project_executable_path(base + '.exe', 'windows') == expected + '.exe'
	os.rmdir_all(base + '.exe')!

	// If the fallback name is also a directory, keep choosing a free name.
	os.mkdir_all(expected)!
	assert project_executable_path(base, 'linux') == expected + '.out'

	os.write_file(os.join_path(project_dir, 'main.v'), 'module main\n\nimport foo\n\nfn main() {\n\tprintln(foo.message())\n\texit(42)\n}\n')!
	os.write_file(os.join_path(child_dir, 'foo.v'), "module foo\n\npub fn message() string {\n\treturn 'DIR_OUTPUT_RAN'\n}\n")!
	os.rmdir_all(expected)!
	run := implicit_output_compile(['run', project_dir])
	assert run.exit_code == 42, run.output
	assert run.output.contains('DIR_OUTPUT_RAN'), run.output
	assert os.is_dir(child_dir)
	assert !os.exists(expected)
}

fn test_compiling_extensionless_input_preserves_source_and_existing_run_output() {
	root := implicit_output_test_root()!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	source := os.join_path(root, 'compile me')
	output := implicit_output_binary(source)
	os.write_file(source, implicit_output_source)!
	build := implicit_output_compile([source])
	assert build.exit_code == 0, build.output
	assert os.read_file(source)! == implicit_output_source
	assert os.is_file(output), build.output
	run := cmdexec.run_with_timeout(output, [], 10_000)
	assert run.exit_code == 37, run.output
	assert run.output.trim_space() == 'IMPLICIT_OUTPUT_RAN'
	// `v run` retains an executable that existed before that invocation.
	rerun := implicit_output_compile(['run', source])
	assert rerun.exit_code == 37, rerun.output
	assert rerun.output.contains('IMPLICIT_OUTPUT_RAN'), rerun.output
	assert os.is_file(output)
	assert os.read_file(source)! == implicit_output_source
}

fn test_running_temporary_input_preserves_source_and_cleans_implicit_output() {
	root := implicit_output_test_root()!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	// Match the mktemp-style input used by the Termux OS probe.
	source := os.join_path(root, 'tmp.abcdef')
	output := implicit_output_binary(source)
	os.write_file(source, implicit_output_source)!
	run := implicit_output_compile(['run', source])
	assert run.exit_code == 37, run.output
	assert run.output.contains('IMPLICIT_OUTPUT_RAN'), run.output
	assert os.read_file(source)! == implicit_output_source
	assert !os.exists(output)
	assert !os.exists(output + '.c')
}

fn test_explicit_output_and_failed_compilation_preserve_extensionless_source() {
	root := implicit_output_test_root()!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	source := os.join_path(root, 'script')
	output := os.join_path(root, 'chosen output' + $if windows { '.exe' } $else { '' })
	os.write_file(source, implicit_output_source)!
	run := implicit_output_compile(['-o', output, 'run', source])
	assert run.exit_code == 37, run.output
	assert run.output.contains('IMPLICIT_OUTPUT_RAN'), run.output
	assert os.is_file(output)
	assert !os.exists(implicit_output_binary(source))
	assert os.read_file(source)! == implicit_output_source

	bad_source := os.join_path(root, 'broken')
	bad_text := 'fn main() { unknown_implicit_output_function() }\n'
	os.write_file(bad_source, bad_text)!
	failed := implicit_output_compile([bad_source])
	assert failed.exit_code != 0, failed.output
	assert failed.output.contains('unknown_implicit_output_function'), failed.output
	assert os.read_file(bad_source)! == bad_text
	assert !os.exists(implicit_output_binary(bad_source))
}

fn test_diagnostic_module_directory_uses_the_same_fixture_mode_as_vv_files() {
	root := os.join_path(os.vtmp_dir(), 'diagnostic_fixture_input_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	module_dir := os.join_path(root, 'vlib', 'v', 'checker', 'tests', 'modules', 'sample')
	os.mkdir_all(module_dir)!
	os.write_file(os.join_path(module_dir, 'main.v'), 'fn main() {}')!
	assert !input_is_legacy_diagnostic_fixture(module_dir)
	os.write_file(module_dir + '.out', 'expected diagnostic')!
	assert input_is_legacy_diagnostic_fixture(module_dir)
	assert input_is_legacy_diagnostic_fixture(module_dir + os.path_separator)
	previous_dir := os.getwd()
	os.chdir(module_dir)!
	defer { os.chdir(previous_dir) or {} }
	assert input_is_legacy_diagnostic_fixture('.')
	assert input_is_legacy_diagnostic_fixture('.' + os.path_separator)
	os.chdir(previous_dir)!

	vv_path := os.join_path(root, 'vlib', 'v', 'checker', 'tests', 'sample.vv')
	os.write_file(vv_path, 'fn main() {}')!
	os.write_file(vv_path.all_before_last('.vv') + '.out', 'expected diagnostic')!
	assert input_is_legacy_diagnostic_fixture(vv_path)

	project_dir := os.join_path(root, 'application')
	os.mkdir_all(project_dir)!
	os.write_file(os.join_path(project_dir, 'main.v'), 'fn main() {}')!
	os.write_file(project_dir + '.out', 'application output')!
	assert !input_is_legacy_diagnostic_fixture(project_dir)
}

fn test_building_v_detection_requires_compiler_entry_paths() {
	assert input_implies_building_v(os.join_path(@VEXEROOT, 'cmd', 'v'))
	assert input_implies_building_v(os.join_path(@VEXEROOT, 'cmd', 'v', 'v.v'))
	assert input_implies_building_v(os.join_path(@VEXEROOT, 'vlib', 'v'))
	assert input_implies_building_v(os.join_path(@VEXEROOT, 'vlib', 'v', 'v.v'))
	assert !input_implies_building_v('v.v')
	assert !input_implies_building_v(os.join_path(os.vtmp_dir(), 'ordinary_program', 'v.v'))
}

// test_nearest_vroot_for_path_does_not_fall_back_to_cwd pins the regression from
// https://github.com/vlang/v/issues/28583: the parent walk must stop at a
// filesystem root instead of continuing through the relative `.` that `os.dir`
// returns for a path without a separator (`os.dir('S:') == '.'` on Windows).
// A walk that continued from `.` probed `./vlib/builtin`, which matches exactly
// when V is run from the V root, so every input outside a V checkout resolved
// `vroot` to `.` and every derived tcc/include path became relative.
fn test_nearest_vroot_for_path_does_not_fall_back_to_cwd() {
	outside := os.join_path(os.vtmp_dir(), 'v_vroot_outside_${os.getpid()}', 'a', 'b')
	os.mkdir_all(outside) or { panic(err) }
	defer {
		os.rmdir_all(os.dir(os.dir(outside))) or {}
	}
	cwd := os.getwd()
	os.chdir(@VMODROOT) or { panic(err) }
	defer {
		os.chdir(cwd) or {}
	}
	input := os.join_path(outside, 'hello.v')
	if root := nearest_vroot_for_path(input) {
		assert root != '.'
		assert os.is_abs_path(root)
		assert is_valid_vroot(root)
	}
}

// test_nearest_vroot_for_path_finds_the_enclosing_checkout keeps the ordinary
// case working: an input inside a V checkout resolves to that checkout.
fn test_nearest_vroot_for_path_finds_the_enclosing_checkout() {
	vroot := @VMODROOT
	input := os.join_path(vroot, 'vlib', 'v', 'driver', 'driver.v')
	root := nearest_vroot_for_path(input) or { panic('vroot not detected for ${input}') }
	assert os.real_path(root) == os.real_path(vroot)
}

// A build that restarts itself after its checker printed warnings, for example to
// leave the module cache, must tell the new process, or the warnings appear twice.
fn test_restart_forwards_printed_checker_notices_once() {
	assert v_internal_checker_notices_printed_flag !in v_restart_diagnostics_flags([])
	v_checker_notices_printed(true)
	assert v_restart_diagnostics_flags([]) == [v_internal_checker_notices_printed_flag]
	assert v_restart_diagnostics_flags(['-nocache', v_internal_checker_notices_printed_flag]) == []string{}
	v_parser_diagnostics_printed(true)
	assert v_restart_diagnostics_flags(['file.v']) == [
		v_internal_parser_diagnostics_printed_flag,
		v_internal_checker_notices_printed_flag,
	]
}

$if freebsd || openbsd || netbsd || dragonfly {
	import runtime
}

fn restore_driver_environment(name string, old_value string, was_set bool) {
	if was_set {
		os.setenv(name, old_value, true)
	} else {
		os.unsetenv(name)
	}
}

fn test_default_selfhost_job_count() {
	assert bsd_prod_selfhost_memory_per_job == u64(2_147_483_648)
	assert default_selfhost_job_count(1, false, true, false, 0) == 1
	assert default_selfhost_job_count(2, false, true, false, 0) == 3
	assert default_selfhost_job_count(8, false, true, false, 0) == 12
	assert default_selfhost_job_count(12, false, true, false, 0) == 12
	assert default_selfhost_job_count(8, false, false, false, 0) == 8
	assert default_selfhost_job_count(1, true, true, false, 0) == 1
	assert default_selfhost_job_count(8, true, true, false, 0) == bsd_selfhost_job_limit
	assert default_selfhost_job_count(8, true, false, false, 0) == bsd_selfhost_job_limit
	assert default_selfhost_job_count(8, true, true, true, 0) == bsd_selfhost_job_limit
	assert default_selfhost_job_count(8, true, true, true, u64(4) * 1024 * 1024 * 1024) == 2
	assert default_selfhost_job_count(8, true, true, true, u64(8) * 1024 * 1024 * 1024) == 4
	assert default_selfhost_job_count(16, true, true, true, u64(16) * 1024 * 1024 * 1024) == 8
}

fn test_self_build_current_hash_is_empty_without_git_metadata() {
	root := os.join_path(os.vtmp_dir(), 'v_self_build_hash_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	assert self_build_current_hash(root) == ''
}

fn test_v_parallel_c_job_count() {
	// A developer may export V3_PARALLEL_CC_JOBS globally; the default-cap
	// assertions below must not see it.
	assert v_parallel_cc_max_jobs == 8
	name := 'V3_PARALLEL_CC_JOBS'
	old_value := os.getenv(name)
	was_set := name in os.environ()
	defer {
		restore_driver_environment(name, old_value, was_set)
	}
	os.unsetenv(name)
	assert v_parallel_c_job_count(0, false, false, false) == 1
	assert v_parallel_c_job_count(24, false, false, false) == v_parallel_cc_max_jobs
	assert v_parallel_c_job_count(24, true, false, false) == v_parallel_cc_max_jobs
	assert v_parallel_c_job_count(16, true, true, false) == v_parallel_cc_max_jobs
	assert v_parallel_c_job_count(1, true, true, true) == 1
	assert v_parallel_c_job_count(4, true, true, true) == 4
	assert v_parallel_c_job_count(16, true, true, true) == bsd_selfhost_parallel_cc_job_limit
}

fn test_v_parallel_c_job_count_env_override_only_raises_the_cap() {
	name := 'V3_PARALLEL_CC_JOBS'
	old_value := os.getenv(name)
	was_set := name in os.environ()
	defer {
		restore_driver_environment(name, old_value, was_set)
	}
	os.setenv(name, '16', true)
	assert v_parallel_c_job_count(24, false, false, false) == 16
	// Still bounded by the jobs actually available.
	assert v_parallel_c_job_count(12, false, false, false) == 12
	assert v_parallel_c_job_count(3, false, false, false) == 3
	// A value below the default cap does not lower it.
	os.setenv(name, '1', true)
	assert v_parallel_c_job_count(24, false, false, false) == v_parallel_cc_max_jobs
	// Non-numeric / empty values fall back to the default.
	os.setenv(name, 'lots', true)
	assert v_parallel_c_job_count(24, false, false, false) == v_parallel_cc_max_jobs
	os.unsetenv(name)
	assert v_parallel_c_job_count(24, false, false, false) == v_parallel_cc_max_jobs
}

fn test_v_parallel_c_unit_count() {
	assert v_parallel_c_unit_count(2, false, false, false, false) == 2 * v_parallel_cc_units_per_job
	assert v_parallel_c_unit_count(2, true, false, true, false) == 2 * v_parallel_cc_units_per_job
	assert v_parallel_c_unit_count(2, true, true, false, false) == 2 * v_parallel_cc_units_per_job
	assert v_parallel_c_unit_count(2, true, true, true, false) == 2
	assert v_parallel_c_unit_count(2, true, true, true, true) == bsd_selfhost_parallel_cc_unit_count
	assert v_parallel_c_unit_count(4, true, true, true, false) == 4
	assert v_parallel_c_unit_count(4, true, true, true, true) == bsd_selfhost_parallel_cc_unit_count
	assert v_parallel_c_unit_count(8, true, true, true, false) == 8
	assert v_parallel_c_unit_count(8, true, true, true, true) == bsd_selfhost_parallel_cc_unit_count
}

fn test_v_large_prod_c_unit_uses_the_compiled_unit_size() {
	assert !v_is_large_prod_c_unit(v_large_prod_c_unit_threshold - 1)
	assert v_is_large_prod_c_unit(v_large_prod_c_unit_threshold)
	assert !v_parallel_c_unit_is_large(v_large_prod_c_unit_threshold - 1, 0, true)
	assert v_parallel_c_unit_is_large(v_large_prod_c_unit_threshold, 0, true)
	assert !v_parallel_c_unit_is_large(v_large_prod_c_unit_threshold - 100, 99, false)
	assert v_parallel_c_unit_is_large(v_large_prod_c_unit_threshold - 100, 100, false)
}

fn test_configure_selfhost_parallelism_uses_bsd_limit() {
	old_vjobs := os.getenv('VJOBS')
	vjobs_was_set := 'VJOBS' in os.environ()
	old_no_overcommit := os.getenv('V3_NO_SELFHOST_JOB_OVERCOMMIT')
	no_overcommit_was_set := 'V3_NO_SELFHOST_JOB_OVERCOMMIT' in os.environ()
	defer {
		restore_driver_environment('VJOBS', old_vjobs, vjobs_was_set)
		restore_driver_environment('V3_NO_SELFHOST_JOB_OVERCOMMIT', old_no_overcommit, no_overcommit_was_set)
	}
	os.unsetenv('VJOBS')
	os.setenv('V3_NO_SELFHOST_JOB_OVERCOMMIT', '1', true)
	$if freebsd || openbsd || netbsd || dragonfly {
		jobs := runtime.nr_jobs()
		configure_selfhost_parallelism(true, false)
		if jobs > bsd_selfhost_job_limit {
			assert os.getenv('VJOBS') == bsd_selfhost_job_limit.str()
		} else {
			assert os.getenv('VJOBS') == ''
		}
	} $else {
		configure_selfhost_parallelism(true, false)
		assert os.getenv('VJOBS') == ''
	}
}

fn test_v_environment_coverage_dir_reads_vcovdir() {
	name := 'VCOVDIR'
	old_value := os.getenv(name)
	was_set := name in os.environ()
	defer {
		restore_driver_environment(name, old_value, was_set)
	}
	os.unsetenv(name)
	assert v_environment_coverage_dir() == ''
	path := os.join_path(os.temp_dir(), 'v_environment_coverage_${os.getpid()}')
	os.setenv(name, path, true)
	assert v_environment_coverage_dir() == os.real_path(path)
}

fn test_v_environment_run_only_reads_vtest_only_fn() {
	name := 'VTEST_ONLY_FN'
	old_value := os.getenv(name)
	was_set := name in os.environ()
	defer {
		restore_driver_environment(name, old_value, was_set)
	}
	os.unsetenv(name)
	assert v_environment_run_only() == []
	os.setenv(name, 'test_one,test_two', true)
	assert v_environment_run_only() == ['test_one', 'test_two']
}

fn test_v_environment_show_test_stats_reads_vtest_show_asserts() {
	name := 'VTEST_SHOW_ASSERTS'
	old_value := os.getenv(name)
	was_set := name in os.environ()
	defer {
		restore_driver_environment(name, old_value, was_set)
	}
	os.unsetenv(name)
	assert !v_environment_show_test_stats()
	os.setenv(name, '1', true)
	assert v_environment_show_test_stats()
}

fn test_single_moduleless_test_does_not_duplicate_a_resolvable_same_dir_module() {
	root := os.join_path(os.temp_dir(), 'v_same_dir_test_import_${os.getpid()}')
	os.rmdir_all(root) or {}
	module_dir := os.join_path(root, 'vlib', 'sample')
	os.mkdir_all(module_dir)!
	defer {
		os.rmdir_all(root) or {}
	}
	test_file := os.join_path(module_dir, 'sample_test.v')
	module_file := os.join_path(module_dir, 'sample.v')
	os.write_file(test_file, 'import sample\n\nfn test_sample() {}\n')!
	os.write_file(module_file, 'module sample\n\npub fn value() int { return 1 }\n')!
	mut prefs := pref.new_preferences()
	prefs.vroot = root
	mut a := flat.FlatAst.new()
	assert same_dir_module_source_files(mut a, test_file, '', prefs) == []
}

fn test_single_moduleless_test_keeps_an_unresolvable_same_dir_fixture_module() {
	root := os.join_path(os.temp_dir(), 'v_same_dir_test_fixture_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	test_file := os.join_path(root, 'fixture_test.v')
	module_file := os.join_path(root, 'helper.v')
	os.write_file(test_file, 'import helper\n\nfn test_helper() {}\n')!
	os.write_file(module_file, 'module helper\n\npub fn value() int { return 1 }\n')!
	mut prefs := pref.new_preferences()
	prefs.vroot = os.join_path(root, 'toolchain')
	mut a := flat.FlatAst.new()
	assert same_dir_module_source_files(mut a, test_file, '', prefs) == [module_file]
}

fn test_single_moduleless_test_keeps_a_keyword_same_dir_fixture_module() {
	root := os.join_path(os.temp_dir(), 'v_same_dir_keyword_fixture_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	test_file := os.join_path(root, 'fixture_test.v')
	module_file := os.join_path(root, 'helper.v')
	os.write_file(test_file, 'import type\n\nfn test_helper() {}\n')!
	os.write_file(module_file, 'module type\n\npub fn value() int { return 1 }\n')!
	mut prefs := pref.new_preferences()
	prefs.vroot = os.join_path(root, 'toolchain')
	mut a := flat.FlatAst.new()
	assert same_dir_module_source_files(mut a, test_file, '', prefs) == [module_file]

	mut imports := []string{}
	append_declared_import(mut imports, 'outer.type')
	append_declared_import(mut imports, 'outer.type { value }')
	assert imports == ['outer.type']
}

fn test_main_module_test_includes_an_implicit_main_source() {
	root := os.join_path(os.temp_dir(), 'v_implicit_main_test_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	test_file := os.join_path(root, 'main_test.v')
	module_file := os.join_path(root, 'main.v')
	os.write_file(test_file, 'module main\n\nfn test_value() {}\n')!
	os.write_file(module_file, 'fn value() int { return 1 }\n')!
	mut prefs := pref.new_preferences()
	mut a := flat.FlatAst.new()
	assert same_dir_module_source_files(mut a, test_file, 'main', prefs) == [module_file]
}

fn test_v_diagnostic_color_option() {
	defer {
		apply_v_diagnostic_color_option('-color')
	}
	apply_v_diagnostic_color_option('-nocolor')
	assert ansi.red('error') == 'error'
	apply_v_diagnostic_color_option('-color')
	assert ansi.red('error') == '\x1b[31merror\x1b[39m'
}

fn test_v_default_diagnostic_color_uses_environment() {
	name := 'VCOLORS'
	old_value := os.getenv(name)
	was_set := name in os.environ()
	defer {
		restore_driver_environment(name, old_value, was_set)
		apply_v_diagnostic_color_option('-color')
	}
	os.setenv(name, 'never', true)
	apply_v_default_diagnostic_color()
	assert ansi.red('error') == 'error'
	os.setenv(name, 'always', true)
	apply_v_default_diagnostic_color()
	assert ansi.red('error') == '\x1b[31merror\x1b[39m'
}

fn test_release_unused_diagnostic_scope_preserves_errors_and_rebinds_notices() {
	mut errors := []types.TypeError{cap: 1}
	mut notices := []types.TypeError{cap: 1}
	scope := prealloc_scope_begin_for_v3()
	errors << types.TypeError{ msg: 'first error' }
	errors << types.TypeError{ msg: 'second error' }
	notices << types.TypeError{ msg: 'first' }
	notices << types.TypeError{ msg: 'second' }
	$if prealloc {
		assert scoped_value_owned(scope, errors.data)
		assert scoped_value_owned(scope, notices.data)
	}
	release_unused_diagnostic_scope(mut errors, mut notices, scope)
	assert errors.len == 2
	assert errors[0].msg == 'first error'
	assert errors[1].msg == 'second error'
	assert notices.len == 0
	assert notices.cap == 0
	notices << types.TypeError{ msg: 'parent owned' }
	assert notices[0].msg == 'parent owned'
}

fn test_embedded_vroot_uses_baked_root_for_a_moved_compiler() {
	assert embedded_vroot(@VEXEROOT, '/private/tmp/moved-v', '/private/tmp/main.v') == @VEXEROOT
}

fn test_impure_v_diagnostics_inspect_ast_nodes_in_every_pure_v_file() {
	root := os.join_path(os.temp_dir(), 'v_impure_v_ast_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	clean_file := os.join_path(root, 'clean.v')
	c_file := os.join_path(root, 'c_usage.v')
	js_file := os.join_path(root, 'js_usage.v')
	allowed_c_file := os.join_path(root, 'allowed.c.v')
	allowed_js_file := os.join_path(root, 'allowed.js.v')
	os.write_file(clean_file, "// C.comment() and JS.comment()\nfn clean() { println('C.foo JS.bar') }\n")!
	os.write_file(c_file, 'fn C.do_work()\nfn use_c(value &C.Widget) { C.do_work() }\n')!
	os.write_file(js_file, 'fn JS.do_work()\nfn use_js(value JS.Number) { JS.do_work() }\n')!
	os.write_file(allowed_c_file, 'fn C.allowed()\nfn use_c() { C.allowed() }\n')!
	os.write_file(allowed_js_file, 'fn JS.allowed()\nfn use_js() { JS.allowed() }\n')!
	prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	a := p.parse_files([clean_file, c_file, js_file, allowed_c_file, allowed_js_file])
	diagnostics := v_impure_v_diagnostics(a)
	assert !diagnostics.any(it.file == clean_file), diagnostics.str()
	assert diagnostics.any(it.file == c_file && it.message.starts_with('C code will not be allowed')), diagnostics.str()

	assert diagnostics.any(it.file == js_file
		&& it.message.starts_with('JS code will not be allowed')), diagnostics.str()

	assert !diagnostics.any(it.file == allowed_c_file), diagnostics.str()
	assert !diagnostics.any(it.file == allowed_js_file), diagnostics.str()
}

fn test_wayland_gg_precheck_inspects_parsed_imports_in_every_user_file() {
	root := os.join_path(os.temp_dir(), 'v_wayland_imports_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	comment_file := os.join_path(root, 'comment.v')
	string_file := os.join_path(root, 'string.v')
	gg_file := os.join_path(root, 'gg.v')
	sapp_file := os.join_path(root, 'sapp.v')
	os.write_file(comment_file, 'module main\n// import gg\nfn comment_only() {}\n')!
	os.write_file(string_file, "module main\nconst import_text = 'import sokol.sapp'\nfn string_only() {}\n")!
	os.write_file(gg_file, 'module main\nimport gg\nfn gg_import() {}\n')!
	os.write_file(sapp_file, 'module main\nimport sokol.sapp\nfn sapp_import() {}\n')!
	prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	mut a := p.parse_files([comment_file, string_file, gg_file, sapp_file])
	assert !parsed_files_import_linux_gg(mut a, [comment_file, string_file])
	directory_files := v_directory_user_files(mut a, root, prefs, false, false)!
	assert directory_files.len == 4
	assert parsed_files_import_linux_gg(mut a, directory_files)
	assert parsed_files_import_linux_gg(mut a, [sapp_file])
}

fn test_linux_wayland_only_session_matches_established_compiler_detection() {
	assert is_linux_wayland_only_session('linux', '', 'wayland-0', '')
	assert is_linux_wayland_only_session('linux', '', '', 'Wayland')
	assert !is_linux_wayland_only_session('linux', ':0', 'wayland-0', 'wayland')
	assert !is_linux_wayland_only_session('macos', '', 'wayland-0', 'wayland')
	assert !is_linux_wayland_only_session('linux', '', '', 'x11')
}

fn test_v_run_only_cache_identity_distinguishes_patterns() {
	assert v_run_only_cache_identity([]) == ''
	first := v_run_only_cache_identity(['test_one'])
	second := v_run_only_cache_identity(['test_two'])
	assert first != second
	left := v_run_only_cache_identity(['a', 'bc'])
	right := v_run_only_cache_identity(['ab', 'c'])
	assert left != right
}

fn test_v_effective_warns_are_errors_includes_prod() {
	assert !v_effective_warns_are_errors(false, false)
	assert v_effective_warns_are_errors(true, false)
	assert v_effective_warns_are_errors(false, true)
	assert v_effective_warns_are_errors(true, true)
}

fn test_v_test_openssl_probe_matches_windows_ci_suppression() {
	assert !v_test_openssl_probe_allowed('windows-test', 'windows')
	assert v_test_openssl_probe_allowed('', 'windows')
	assert v_test_openssl_probe_allowed('linux-test', 'linux')
}

fn test_v_test_openssl_probe_uses_version_subcommand() {
	probe := v_test_openssl_dependency_probe('openssl', 'openssl')
	assert probe.command == 'openssl'
	assert probe.args == ['version']
	assert probe.pkgconfig_name == 'openssl'
}

fn test_v_test_standard_dependency_probes_match_test_runner() {
	node := v_test_standard_dependency_probe('present_node') or { panic('missing Node probe') }
	assert node.command == 'node'
	assert node.args == ['--version']
	assert node.pkgconfig_name == ''

	python := v_test_standard_dependency_probe('present_python') or {
		panic('missing Python probe')
	}
	assert python.command == 'python'
	assert python.args == ['--version']
	assert python.pkgconfig_name == 'python3'

	ruby := v_test_standard_dependency_probe('present_ruby') or { panic('missing Ruby probe') }
	assert ruby.command == 'ruby'
	assert ruby.args == ['--version']
	assert ruby.pkgconfig_name == 'ruby'

	go_probe := v_test_standard_dependency_probe('present_go') or { panic('missing Go probe') }
	assert go_probe.command == 'go'
	assert go_probe.args == ['version']
	assert go_probe.pkgconfig_name == ''
}

fn test_v_test_started_redis_accepts_an_unrewritten_process_title() {
	// `set-proc-title no` keeps the original command line, which does not show the port.
	assert v_test_process_line_is_server('started_redis', ' 1234 ?        Ssl    0:10 redis-server /tmp/redis.conf')
	assert v_test_process_line_is_server('started_redis', ' 1234 ?        Ssl    0:10 redis-server *:6379')
}

fn test_v_test_started_redis_matches_the_whole_port() {
	assert !v_test_process_line_is_server('started_redis', ' 1234 ?        Ssl    0:10 redis-server *:63790')
	assert !v_test_process_line_is_server('started_redis', ' 1234 ?        Ssl    0:10 redis-server 127.0.0.1:54321')
}

fn test_v_test_started_defines_match_their_process_names() {
	assert v_test_process_line_is_server('started_mysqld', ' 1234 ?        Ssl    0:10 /usr/sbin/mysqld')
	assert v_test_process_line_is_server('started_postgres', ' 1234 ?        Ss     0:10 postgres -D /var/lib/postgres')
	assert v_test_process_line_is_server('started_mssql', ' 1234 ?        Ssl    0:10 /opt/mssql/bin/sqlservr')
	assert !v_test_process_line_is_server('started_mysqld', ' 1234 ?        Ssl    0:10 redis-server *:6379')
	assert !v_test_process_line_is_server('started_unknown', ' 1234 ?        Ssl    0:10 redis-server *:6379')
}

fn test_v_test_build_defines_populates_referenced_standard_dependencies() {
	name := 'VBUILD_DEFINES'
	old_value := os.getenv(name)
	was_set := name in os.environ()
	defer {
		restore_driver_environment(name, old_value, was_set)
	}
	os.unsetenv(name)
	for define in ['present_node', 'present_python', 'present_ruby', 'present_go'] {
		probe := v_test_standard_dependency_probe(define) or {
			assert false, 'missing dependency probe for ${define}'
			continue
		}
		defines := v_test_build_defines('${define}?', [])
		assert (define in defines) == v_test_dependency_probe_present(probe)
	}
}

fn test_v_build_constraints_are_evaluated_only_for_direct_tests() {
	root := os.join_path(os.temp_dir(), 'v_test_constraint_routing_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	malformed_file := os.join_path(root, 'ordinary.v')
	false_test_file := os.join_path(root, 'false_test.v')
	os.write_file(malformed_file, '// vtest build: ((malformed\nmodule main\n')!
	os.write_file(false_test_file, '// vtest build: windows && linux\nmodule main\n')!
	target := pref.host_target()
	assert !v_direct_test_input_is_incompatible(false, malformed_file, 'c', target, 'clang', false, [])
	assert v_direct_test_input_is_incompatible(true, false_test_file, 'c', target, 'clang', false, [])
}

fn test_v_test_sqlite_present_uses_bundled_windows_source() {
	root := os.join_path(os.temp_dir(), 'v_test_sqlite_present_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'thirdparty', 'sqlite'))!
	defer {
		os.rmdir_all(root) or {}
	}
	assert !v_test_sqlite_present('windows', root)
	os.write_file(os.join_path(root, 'thirdparty', 'sqlite', 'sqlite3.c'), '')!
	assert v_test_sqlite_present('windows', root)
}

fn test_v_prod_c_optimization_flags_skip_lto_for_tcc() {
	assert v_prod_c_optimization_flags(true, false, false, false, false, false, false, '') == [
		'-O3',
		'-flto',
	]
	assert v_prod_c_optimization_flags(true, false, false, false, true, false, false, '') == [
		'-O2',
		'-flto',
	]
	assert v_prod_c_optimization_flags(true, false, false, false, true, true, false, '') == [
		'-O2',
		'-flto',
		'-mllvm',
		'-inline-threshold=75',
	]
	assert v_prod_c_optimization_flags(true, false, false, false, false, false, true, '') == [
		'-O3',
	]
	assert v_prod_c_optimization_flags(true, false, true, false, false, false, false, '') == [
		'-O3',
	]
	assert v_prod_c_optimization_flags(true, false, false, true, false, false, false, '') == [
		'-O3',
	]
	assert v_prod_c_optimization_flags(false, false, false, false, false, false, false, '') == []
	assert v_prod_c_optimization_flags(true, true, false, false, false, false, false, '') == []
	assert !v_is_large_prod_c_unit(v_large_prod_c_unit_threshold - 1)
	assert v_is_large_prod_c_unit(v_large_prod_c_unit_threshold)
}

fn test_v_prod_c_optimization_flags_explicit_level() {
	// An explicit -O level is honored verbatim, without -prod and without -flto.
	for level in ['0', '1', '2', '3', 's', 'z'] {
		assert v_prod_c_optimization_flags(false, false, false, false, false, false, false, level) == [
			'-O' + level,
		]
	}
	// With -prod the explicit level replaces the default but keeps -flto.
	assert v_prod_c_optimization_flags(true, false, false, false, false, false, false, '1') == [
		'-O1',
		'-flto',
	]
	// The large-TU carve-out applies only to the -prod default, never to an
	// explicit level: the user asked for exactly this.
	assert v_prod_c_optimization_flags(true, false, false, false, true, true, false, '3') == [
		'-O3',
		'-flto',
	]
	// -no-prod-options drops the automatic flags but keeps the explicit level,
	// and the -flto exclusions still apply to it.
	assert v_prod_c_optimization_flags(true, true, false, false, false, false, false, 's') == [
		'-Os',
	]
	assert v_prod_c_optimization_flags(true, false, true, false, false, false, false, '2') == [
		'-O2',
	]
	assert v_prod_c_optimization_flags(true, false, false, false, false, false, true, '2') == [
		'-O2',
	]
}

fn test_v_c_flag_opt_level_reads_standalone_levels() {
	// Only a standalone -O flag carries a level: prefixes, suffixes and
	// -D values that merely mention one do not.
	for level in ['0', '1', '2', '3', 's', 'z'] {
		assert v_c_flag_opt_level('-O' + level) == level
	}
	for not_a_level in ['', '-O', '-O4', '-Ofast', '-O2x', '-DNAME=-O2', '-o', '-g'] {
		assert v_c_flag_opt_level(not_a_level) == '', not_a_level
	}
}

fn test_v_prod_c_object_optimization_flags_keep_cached_objects_out_of_lto() {
	assert v_prod_c_object_optimization_flags(true, false, false, false, false, '') == [
		'-O3',
	]
	assert v_prod_c_object_optimization_flags(true, false, false, true, false, '') == [
		'-O3',
	]
	assert v_prod_c_object_optimization_flags(false, false, false, false, false, '') == []
	assert v_prod_c_object_optimization_flags(true, true, false, false, false, '') == []
	assert v_prod_c_object_optimization_flags(false, false, false, false, false, '2') == [
		'-O2',
	]
}

fn test_effective_c_compiler_name_detects_path_valued_tcc() {
	for target_os in ['macos', 'windows'] {
		target := pref.target_from(target_os, 'amd64')!
		for compiler in ['/opt/tcc/bin/tcc', '/opt/tcc/bin/tcc.exe', r'C:\tools\tcc.exe'] {
			assert effective_c_compiler_name(compiler, target) == 'tinyc', compiler
		}
	}
}

fn test_effective_c_compiler_name_detects_tcc_with_windows_executable_suffix() {
	$if windows {
		root := os.join_path(os.vtmp_dir(), 'v_effective_tcc_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		tcc := os.join_path(root, 'tcc')
		exe := tcc + '.exe'
		target := pref.target_from('macos', 'amd64')!
		assert os.find_abs_path_of_executable(tcc)! == tcc
		assert effective_c_compiler_name(tcc, target) == 'tinyc'

		// Use a real executable with a TinyCC basename without requiring a TinyCC install.
		os.cp(@VEXE, exe)!
		assert os.find_abs_path_of_executable(tcc)! == exe
		old_path := os.getenv_opt('PATH')
		defer {
			if value := old_path {
				os.setenv('PATH', value, true)
			} else {
				os.unsetenv('PATH')
			}
		}
		os.setenv('PATH', root, true)
		for target_os in ['macos', 'windows'] {
			cross_target := pref.target_from(target_os, 'amd64')!
			for compiler in ['tcc', 'tcc.exe', tcc, exe] {
				assert effective_c_compiler_name(compiler, cross_target) == 'tinyc', compiler
			}
		}
	}
}

fn test_v_windows_batch_command_uses_windows_quoting() {
	command := v_windows_batch_command('C:\\Program Files\\LLVM\\clang.exe', [
		'-IC:\\SDK Files\\include',
		'-DNAME="V compiler"',
		'100% ready!',
	])
	assert command.starts_with('"C:\\Program Files\\LLVM\\clang.exe" ')
	assert command.contains('"-IC:\\SDK Files\\include"')
	assert command.contains('"-DNAME=\\"V compiler\\""')
	assert command.ends_with('"100%% ready!"')
	assert !command.contains("'C:\\Program Files")
}

fn test_v_posix_shell_command_quotes_every_argument() {
	command := v_posix_shell_command('clang', [r'/tmp/proj\name', 'plain', "it's"])
	assert command == "'clang' '/tmp/proj\\name' 'plain' 'it'\\''s'"
}

fn test_record_user_define_normalizes_nonempty_valued_defines() {
	mut defines := []string{}
	mut values := map[string]string{}
	record_user_define(mut defines, mut values, 'feature=enabled')
	assert defines == ['feature', 'feature=enabled']
	assert values['feature'] == 'enabled'

	record_user_define(mut defines, mut values, 'empty=')
	assert 'empty' !in defines
	assert 'empty=' in defines
	assert values['empty'] == ''
}

// The clone that promotes transform results out of a disposable arena must keep
// the frozen table of resolved source paths, because cgen reads it.
fn test_clone_after_transform_keeps_the_frozen_source_path_table() {
	mut a := flat.FlatAst.new()
	// An answer only the table can give, so a fallback resolution would show.
	a.resolved_source_paths['written.v'] = 'recorded.v'
	a.resolve_source_paths()
	cloned := clone_flat_ast_after_transform(&a)
	assert cloned.source_paths_frozen
	assert cloned.real_source_path('written.v') == 'recorded.v'
}

fn test_clone_after_transform_keeps_cached_vlib_flag_ownership() {
	header := os.join_path(os.vtmp_dir(), 'cache', 'builtin.vh')
	source := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'segfault_handler_nix.c.v')
	mut a := flat.FlatAst.new()
	a.cached_header_sources[header] = source
	a.cached_header_module_sources[header] = [source]
	a.add_node(flat.Node{ kind: .file, value: header })
	a.add_node(flat.Node{ kind: .module_decl, value: 'builtin' })
	a.add_node(flat.Node{ kind: .directive, value: 'flag', typ: flat.source_type_id('@VEXEROOT/vlib/builtin/segfault_handler_nix.o') })
	cloned := clone_flat_ast_after_transform(&a)
	// Changing the original map must not reclassify the clone's vlib directive.
	a.cached_header_sources[header] = os.join_path(os.vtmp_dir(), 'project', 'main.v')
	a.cached_header_module_sources[header] = [os.join_path(os.vtmp_dir(), 'project', 'main.v')]
	assert cloned.cached_header_sources[header] == source
	assert cloned.cached_header_module_sources[header] == [source]
	flags := cgen.cache_project_flag_groups(cloned, @VEXEROOT, pref.host_target(),
		map[string]string{}, map[string]bool{})
	assert flags == []
}

fn test_scoped_type_metadata_preserves_generic_interface_parameters() {
	$if !prealloc {
		return
	}
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.interface_names[flat.source_type_id('Store')] = true
	tc.fn_ret_types['Store[T].get'] = types.Type(types.int_)
	scope := prealloc_scope_begin_for_v3()
	tc.interface_generic_params[flat.source_type_id('Store'.clone())] = types.generic_param_ids(['T'.clone()])
	prealloc_scope_leave_for_v3(scope)
	promote_scoped_type_metadata(mut tc)
	params := tc.interface_generic_params[flat.source_type_id('Store')]
	assert !scoped_value_owned(scope, params.data)
	assert params == [flat.source_type_id('T')]
	prealloc_scope_free_for_v3(scope)
	key := tc.interface_method_signature_key(flat.source_type_id('Store'), 'get') or { panic('missing interface method') }
	assert key == 'Store[T].get'
}

fn test_translated_module_attributes_are_detected_for_prefix_regeneration() {
	mut a := flat.FlatAst.new()
	id := a.add_node(flat.Node{ kind: .module_decl, value: 'main' })
	assert !program_has_translated_module_attributes(&a)
	a.add_node(flat.Node{
		kind:    .directive
		value:   '@attributes:${int(id)}'
		payload: flat.node_payload(['translated'])
	})
	assert program_has_translated_module_attributes(&a)
}

fn test_scoped_ast_storage_copy_preserves_persistent_text_and_promotes_retiring_payloads() {
	$if !prealloc {
		return
	}
	mut a := flat.FlatAst.new()
	_, canonical := a.intern_text('persistent value')
	a.add_node(flat.Node{ kind: .ident, value: canonical })
	persistent_ptr := uint(voidptr(a.nodes[0].value.str))
	constraints := ['persistent constraint'.clone()]
	scope := prealloc_scope_begin_for_v3()
	value := 'retiring value'.clone()
	typ := 'retiring type'.clone()
	param := 'retiring parameter'.clone()
	mut generated := flat.Node{ kind: .fn_decl, value: value, typ: flat.source_type_id(typ) }
	generated.set_generic_params_and_constraints([param], constraints)
	a.nodes << generated
	prealloc_scope_leave_for_v3(scope)
	cloned := clone_flat_ast_after_transform_from_scope(&a, scope)
	assert uint(voidptr(cloned.nodes[0].value.str)) == persistent_ptr
	assert !scoped_value_owned(scope, cloned.nodes.data)
	assert !scoped_value_owned(scope, cloned.nodes[1].value.str)
	assert !scoped_value_owned(scope, cloned.nodes[1].typ_text().str)
	assert !scoped_value_owned(scope, cloned.nodes[1].payload_ptr())
	assert !scoped_value_owned(scope, cloned.nodes[1].generic_params().data)
	assert !scoped_value_owned(scope, cloned.nodes[1].generic_params()[0].str)
	prealloc_scope_free_for_v3(scope)
	assert cloned.nodes[1].value == 'retiring value'
	assert cloned.nodes[1].typ_text() == 'retiring type'
	assert cloned.nodes[1].generic_params() == ['retiring parameter']
	assert cloned.nodes[1].generic_constraints() == constraints
}

fn test_scoped_generic_constraint_ids_survive_all_payload_promotion_paths() {
	$if !prealloc {
		return
	}
	for mode in 0 .. 3 {
		mut a := flat.FlatAst.new()
		a.add_node(flat.Node{ kind: .fn_decl })
		scope := prealloc_scope_begin_for_v3()
		constraint := flat.source_type_id('support.Constraint[[]int]'.clone())
		mut node := flat.Node{ kind: .fn_decl, value: 'generic'.clone() }
		node.set_generic_params_and_constraint_ids(['T'.clone()], [constraint])
		a.nodes[0] = node
		prealloc_scope_leave_for_v3(scope)
		match mode {
			0 { promote_scoped_node(mut a.nodes[0], scope) }
			1 { canonicalize_scoped_node(mut a, 0, scope) }
			else {
				mut cache_ptrs := [4096]voidptr{init: unsafe { nil }}
				mut cache_values := [4096]string{}
				canonicalize_scoped_node_cached(mut a, 0, scope, mut cache_ptrs, mut cache_values)
			}
		}
		assert !scoped_value_owned(scope, a.nodes[0].payload_ptr())
		assert !scoped_value_owned(scope, a.nodes[0].generic_params().data)
		assert !scoped_value_owned(scope, a.nodes[0].generic_params()[0].str)
		assert !scoped_value_owned(scope, a.nodes[0].generic_constraint_ids().data)
		prealloc_scope_free_for_v3(scope)
		assert a.nodes[0].generic_params() == ['T']
		assert a.nodes[0].generic_constraint_ids() == [constraint]
		assert a.nodes[0].generic_constraints() == ['support.Constraint[[]int]']
	}
}

fn js_test_skip_root() !string {
	root := os.join_path(os.vtmp_dir(), 'v js test skip ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	return root
}

fn test_js_test_selection_follows_the_backend() {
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
			// The JS backend selects JS tests; every other backend skips them.
			is_js := backend == 'js'
			assert pref.is_test_file_for_backend(js_test, backend) == is_js
			assert pref.is_test_file_for_platform(js_test, backend, target) == is_js
			expected := if is_js { [js_test, native_test] } else { [native_test] }
			assert pref.get_test_v_files_from_dir_for_target(root, [], backend, target) == expected
			for is_test_command in [false, true] {
				assert v_direct_test_input_is_incompatible(is_test_command, js_test, backend,
					target, 'clang', false, []) == !is_js
			}
			assert !v_direct_test_input_is_incompatible(false, native_test, backend, target,
				'clang', false, [])
			assert !v_direct_test_input_is_incompatible(false, js_source, backend, target,
				'clang', false, [])
		}
	}
	// Other backend-qualified tests keep their existing selection rules.
	assert pref.is_test_file_for_backend('native_test.c.v', 'c')
	assert pref.is_test_file_for_backend('native_test.wasm.v', 'wasm')
	assert !v_direct_test_input_is_incompatible(false, os.join_path(root, 'missing_test.js.v'),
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
		is_js := backend == 'js'
		// The JS backend parses JS test files; other backends skip them before
		// parsing. `test` is covered by vtest_test.v, since the launcher
		// dispatches it to vtest.
		for command in ['', 'run'] {
			mut args := ['-no-retry-compilation', '-nocache', '-cc', cc, '-b', backend]
			if command.len > 0 {
				args << command
			}
			args << source
			result := cmdexec.run_with_timeout(vexe, args, 120_000)
			if is_js {
				// The deliberately invalid source is a compile error for js.
				assert result.exit_code != 0, result.output
			} else {
				assert result.exit_code == 0, result.output
				assert result.output.trim_space() == 'SKIP ${source}', result.output
			}
		}
		quiet := cmdexec.run_with_timeout(vexe, ['-no-retry-compilation', '-silent', '-cc', cc,
			'-b', backend, source], 120_000)
		if is_js {
			assert quiet.exit_code != 0, quiet.output
		} else {
			assert quiet.exit_code == 0, quiet.output
			assert quiet.output == '', quiet.output
		}
	}
	// Match the command emitted by testing.TestSession, including an output path.
	output := os.join_path(root, 'unexpected.js')
	result := cmdexec.run_with_timeout(vexe, ['-no-retry-compilation', '-skip-running', '-b', 'js',
		'-o', output, source], 120_000)
	assert result.exit_code != 0, result.output
	assert !os.exists(output)
	assert !os.exists(source[..source.len - 2])
	assert !os.exists(source[..source.len - 2] + '.js')
	// A plain program still compiles to JavaScript.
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
	if !v_usable_tcc_compiler(bundled_tcc, @VEXEROOT) {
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
