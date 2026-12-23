import os
import v.cmdexec

const vexe = @VEXE
const tests_dir = os.dir(@FILE)
const v_dir = os.dir(tests_dir)
const v_src = os.join_path(v_dir, 'v.v')

const test_file_cli_shared_runner = find_test_file_cli_shared_runner()
const test_file_cli_runner = if test_file_cli_shared_runner != '' {
	test_file_cli_shared_runner
} else {
	os.join_path(os.temp_dir(), 'v_test_file_cli_runner_${os.getpid()}') + $if windows { '.exe' } $else { '' }
}

fn find_test_file_cli_shared_runner() string {
	// These tests exercise the standalone driver's test command.
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3')
	if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v_src) {
		return os.real_path(shared)
	}
	return ''
}

fn testsuite_begin() {
	if test_file_cli_shared_runner != '' {
		return
	}
	build :=
		os.exec([vexe, '-gc', 'none', '-o', test_file_cli_runner, '${v_src}'])
	assert build.exit_code == 0, build.output
}

fn testsuite_end() {
	if test_file_cli_shared_runner == '' {
		os.rm(test_file_cli_runner) or {}
	}
}

// test_direct_test_file_run_executes_harness validates `v3 foo_test.v` behavior.
fn test_direct_test_file_run_executes_harness() {
	v_bin := test_file_cli_runner
	tmp_dir := os.join_path(os.temp_dir(), 'v_test_file_cli_run_${os.getpid()}')
	os.rmdir_all(tmp_dir) or {}
	os.mkdir_all(tmp_dir)!
	defer {
		os.rmdir_all(tmp_dir) or {}
	}

	fail_src := os.join_path(tmp_dir, 'failing_test.v')
	os.write_file(fail_src, 'fn test_failure() {\n\tassert false\n}\n')!
	pass_src := os.join_path(tmp_dir, 'passing_test.v')
	os.write_file(pass_src, 'fn test_success() {\n\tassert true\n}\n')!
	module_test_src := os.join_path(tmp_dir, 'module_test.v')
	os.write_file(module_test_src, 'module helper

fn test_non_main_module() {
	assert true
}
')!
	module_test_bin := os.join_path(tmp_dir, 'module_test')
	propagation_test_src := os.join_path(tmp_dir, 'propagation_test.v')
	os.write_file(propagation_test_src, 'import os

fn test_implicit_result_propagation() {
	path := os.join_path(os.temp_dir(), "v_test_propagation_${os.getpid()}")
	os.write_file(path, "ok")!
	os.rm(path)!
}
')!

	fail_job := spawn cmdexec.run_in(v_bin, ['failing_test.v'], tmp_dir)
	pass_job := spawn cmdexec.run_in(v_bin, ['passing_test.v'], tmp_dir)
	propagation_job := spawn cmdexec.run_in(v_bin, ['propagation_test.v'], tmp_dir)
	module_test_build := os.exec([v_bin, '-o', module_test_bin, module_test_src])
	fail := fail_job.wait()
	pass := pass_job.wait()
	propagation_test := propagation_job.wait()

	assert fail.exit_code != 0, fail.output
	// The failure is reported in the V test runner format (e814006e31).
	assert fail.output.contains('failing_test.v:2: fn test_failure'), fail.output
	assert fail.output.contains('assert false'), fail.output
	assert pass.exit_code == 0, pass.output
	assert module_test_build.exit_code == 0, module_test_build.output
	module_test_run := os.exec([module_test_bin])
	assert module_test_run.exit_code == 0, module_test_run.output
	assert propagation_test.exit_code == 0, propagation_test.output
}

// A test beside a source in a v.mod `subdirs` directory needs every source in
// that virtual module, not only files in the test's physical directory.
fn test_direct_test_file_in_virtual_module_directory_includes_sibling_subdirs() {
	v_bin := test_file_cli_runner
	root := os.join_path(os.temp_dir(), 'v_virtual_module_test_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'ui'))!
	os.mkdir_all(os.join_path(root, 'platform'))!
	defer {
		os.rmdir_all(root) or {}
	}

	os.write_file(os.join_path(root, 'v.mod'), "Module {
	name: 'virtual_module_test'
	subdirs: ['ui', 'platform']
}
")!
	os.write_file(os.join_path(root, 'ui', 'ui.v'), 'module virtual_module_test

fn ui_value() int {
	return 40
}
')!
	os.write_file(os.join_path(root, 'platform', 'platform.v'), 'module virtual_module_test

fn platform_value() int {
	return 2
}
')!
	test_file := os.join_path(root, 'ui', 'ui_test.v')
	os.write_file(test_file, 'module virtual_module_test

fn test_virtual_module_sources_are_available() {
	assert ui_value() + platform_value() == 42
}
')!
	test_bin := os.join_path(root, 'virtual_module_test')
	build := os.exec([v_bin, '-o', test_bin, test_file])
	assert build.exit_code == 0, build.output
	run := os.exec([test_bin])
	assert run.exit_code == 0, run.output
}

fn test_directory_test_command_sets_test_define_before_parsing_inputs() {
	v_bin := test_file_cli_runner
	tmp_dir := os.join_path(os.temp_dir(), 'v_test_directory_define_${os.getpid()}')
	os.rmdir_all(tmp_dir) or {}
	os.mkdir_all(tmp_dir)!
	defer {
		os.rmdir_all(tmp_dir) or {}
	}

	support_src := os.join_path(tmp_dir, 'support.v')
	os.write_file(support_src, 'fn value_for_test() bool {
	return true
}
')!
	test_src := os.join_path(tmp_dir, 'directory_test.v')
	os.write_file(test_src, 'fn test_test_define_and_support_file() {
	$if test {
		assert value_for_test()
	} $else {
		assert false
	}
}
')!
	bin := os.join_path(tmp_dir, 'directory_tests')
	result :=
		os.exec([v_bin, 'test', tmp_dir, '-o', bin])
	assert result.exit_code == 0, result.output
}

fn test_directory_test_command_filters_define_suffixes() {
	v_bin := test_file_cli_runner
	tmp_dir := os.join_path(os.temp_dir(), 'v_test_directory_suffixes_${os.getpid()}')
	os.rmdir_all(tmp_dir) or {}
	os.mkdir_all(tmp_dir)!
	defer {
		os.rmdir_all(tmp_dir) or {}
	}

	os.write_file(os.join_path(tmp_dir, 'feature_d_ssl_test.v'), 'fn test_with_ssl() {
	$if ssl ? {
		assert true
	} $else {
		assert false
	}
}
')!
	os.write_file(os.join_path(tmp_dir, 'feature_notd_ssl_test.v'), 'fn test_without_ssl() {
	$if ssl ? {
		assert false
	} $else {
		assert true
	}
}
')!
	without_ssl_bin := os.join_path(tmp_dir, 'tests_without_ssl')
	with_ssl_bin := os.join_path(tmp_dir, 'tests_with_ssl')
	without_ssl_job := spawn os.exec([v_bin, 'test', tmp_dir, '-o', without_ssl_bin])
	with_ssl := os.exec([v_bin, '-d', 'ssl', 'test', tmp_dir, '-o', with_ssl_bin])
	without_ssl := without_ssl_job.wait()
	assert without_ssl.exit_code == 0, without_ssl.output
	assert with_ssl.exit_code == 0, with_ssl.output
}

// test_run_forwards_all_args_after_input_file validates that `v3 run app.v ...`
// forwards every argument after the input file to the program, including
// `-`-prefixed flags like `--help` (which must not be swallowed as compiler flags).
fn test_run_forwards_all_args_after_input_file() {
	v_bin := test_file_cli_runner
	tmp_dir := os.join_path(os.temp_dir(), 'v_run_args_cli_${os.getpid()}')
	os.rmdir_all(tmp_dir) or {}
	os.mkdir_all(tmp_dir)!
	defer {
		os.rmdir_all(tmp_dir) or {}
	}

	app_src := os.join_path(tmp_dir, 'app.v')
	os.write_file(app_src, "import os\nfn main() {\n\tprintln(os.args[1..].join('|'))\n}\n")!
	res :=
		cmdexec.run_in(v_bin, ['run', 'app.v', '--help', 'pos', '--flag=1'], tmp_dir)
	assert res.exit_code == 0, res.output
	assert res.output.contains('--help|pos|--flag=1'), res.output
}
