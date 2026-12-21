import os
import v.cmdexec
import v.tempname

const v_bin = @VEXE
const harness_fixture_dir = os.join_path(os.vtmp_dir(), 'v_test_harness_${tempname.unique_token()}')
const harness_entry_point = $if windows { 'int wmain(' } $else { 'int main(' }

fn testsuite_begin() {
	os.mkdir(harness_fixture_dir) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(harness_fixture_dir) or {}
}

fn run_harness_compiler(compiler string, args []string) os.Result {
	return cmdexec.run_in_merged_with_env(compiler, args, '', {
		'VFLAGS': ''
	})
}

fn write_source(name string, suffix string, src string) string {
	src_path := os.join_path(harness_fixture_dir, 'v_${name}${suffix}')
	os.write_file(src_path, src) or { panic(err) }
	return src_path
}

fn write_project(name string, files map[string]string) string {
	root := os.join_path(harness_fixture_dir, 'v_${name}')
	os.rmdir_all(root) or {}
	for rel, src in files {
		path := os.join_path(root, rel)
		os.mkdir_all(os.dir(path)) or { panic(err) }
		os.write_file(path, src) or { panic(err) }
	}
	return root
}

fn gen_c(compiler string, name string, suffix string, src string) string {
	return gen_c_flags(compiler, name, suffix, src, '')
}

fn gen_c_flags(compiler string, name string, suffix string, src string, flags string) string {
	src_path := write_source(name, suffix, src)
	c_path := os.join_path(harness_fixture_dir, 'v_${name}.c')
	os.rm(c_path) or {}
	compile := run_harness_compiler(compiler, [
		...(os.split_args(flags) or { panic(err) }),
		src_path,
		'-b',
		'c',
		'-o',
		c_path,
	])
	assert compile.exit_code == 0, '${name}: C output failed: ${compile.output}'
	assert os.exists(c_path), '${name}: missing generated C file ${c_path}'
	return os.read_file(c_path) or { panic(err) }
}

fn compile_and_run(compiler string, name string, suffix string, src string) os.Result {
	return compile_and_run_flags(compiler, name, suffix, src, '')
}

fn compile_and_run_flags(compiler string, name string, suffix string, src string, flags string) os.Result {
	src_path := write_source(name, suffix, src)
	bin_path := os.join_path(harness_fixture_dir, 'v_${name}')
	compile := run_harness_compiler(compiler, [
		...(os.split_args(flags) or { panic(err) }),
		src_path,
		'-b',
		'c',
		'-o',
		bin_path,
	])
	assert compile.exit_code == 0, '${name}: compile failed: ${compile.output}'
	assert !compile.output.contains("undefined reference to `main'"), compile.output
	return os.exec([bin_path])
}

fn compile_and_run_with_stats(compiler string, name string, suffix string, src string) os.Result {
	src_path := write_source(name, suffix, src)
	bin_path := os.join_path(harness_fixture_dir, 'v_${name}')
	return run_harness_compiler(compiler, ['-stats', src_path, '-b', 'c', '-o', bin_path])
}

fn test_v_test_file_harness_formats_propagation_paths_safely() {
	run_only := os.getenv('VTEST_ONLY_FN')
	os.unsetenv('VTEST_ONLY_FN')
	defer {
		if run_only.len > 0 {
			os.setenv('VTEST_ONLY_FN', run_only, true)
		}
	}
	run := compile_and_run(v_bin, 'harness_propagation_%s_path', '_test.v', "fn test_failure() ! {
	return error('bad result')
}
")
	assert run.exit_code != 0
	assert run.output.contains('v_harness_propagation_%s_path_test.v')
	assert run.output.contains('fn test_failure failed propagation with error: bad result')
}

fn test_v_test_body_formats_propagation_paths_safely() {
	run_only := os.getenv('VTEST_ONLY_FN')
	os.unsetenv('VTEST_ONLY_FN')
	defer {
		if run_only.len > 0 {
			os.setenv('VTEST_ONLY_FN', run_only, true)
		}
	}
	run := compile_and_run(v_bin, 'body_propagation_%s_path', '_test.v', "fn fail() ! {
	return error('bad result')
}

fn test_failure() {
	fail()!
}
")
	assert run.exit_code != 0
	assert run.output.contains('v_body_propagation_%s_path_test.v')
	assert run.output.contains('fn test_failure failed propagation with error: bad result')
}

fn test_v_option_returning_test_reports_propagated_result_error() {
	run_only := os.getenv('VTEST_ONLY_FN')
	os.unsetenv('VTEST_ONLY_FN')
	defer {
		if run_only.len > 0 {
			os.setenv('VTEST_ONLY_FN', run_only, true)
		}
	}
	run := compile_and_run(v_bin, 'option_propagation', '_test.v', "fn fail() !int {
	return error('result sentinel')
}

fn test_option_failure() ? {
	value := fail()!
	assert value == 42
}

@[assert_continues]
fn test_empty_after_assert() ? {
	assert false
	return none
}

fn test_catches_other_test() {
	test_option_failure() or { return }
	assert false
}
")
	assert run.exit_code != 0
	assert run.output.contains('fn test_option_failure failed propagation with error: result sentinel'), run.output
	assert run.output.contains('fn test_empty_after_assert failed propagation with error: none'), run.output
	assert run.output.count('failed propagation with error:') == 2, run.output

	os.setenv('VTEST_ONLY_FN', 'test_catches_*', true)
	defer { os.unsetenv('VTEST_ONLY_FN') }
	filtered := compile_and_run_with_stats(v_bin, 'option_filter', '_test.v', "import os

fn fail() ! {
	return error('filtered result sentinel')
}

fn test_option_failure() ? {
	fail()!
}

fn test_catches_other_test() {
	test_option_failure() or { return }
	assert false
}

fn catch_in_worker() {
	test_option_failure() or { return }
	assert false
}

fn test_catches_worker_failure() {
	first := spawn catch_in_worker()
	second := spawn catch_in_worker()
	first.wait()
	second.wait()
}

fn test_catches_recursive_failure() ? {
	if os.getenv('VTEST_HARNESS_RECURSION') == '' {
		os.setenv('VTEST_HARNESS_RECURSION', '1', true)
		test_catches_recursive_failure() or { return }
		assert false
		return
	}
	fail()!
}
")
	assert filtered.exit_code == 0, filtered.output
	assert filtered.output.contains('3 passed, 3 total'), filtered.output
	assert !filtered.output.contains('filtered result sentinel'), filtered.output
}

fn test_v_option_test_marker_skips_imported_module_test_fns() {
	root := write_project('option_marker_module', {
		'mymod/mymod.v': 'module mymod

fn helper() ?int {
	return none
}

pub fn test_thing() ? {
	x := helper()?
	assert x == 1
}
'
		'b_test.v':      'import mymod

fn test_a() {
	mymod.test_thing() or { return }
	assert false
}
'
	})
	c_path := os.join_path(root, 'out.c')
	gen := run_harness_compiler(v_bin, [os.join_path(root, 'b_test.v'), '-o', c_path])
	assert gen.exit_code == 0, gen.output
	c_code := os.read_file(c_path) or { panic(err) }
	fn_start := c_code.index('mymod__test_thing(void) {') or {
		panic('missing mymod__test_thing definition')
	}
	fn_end := c_code.index_after('\n}', fn_start) or { c_code.len }
	assert !c_code[fn_start..fn_end].contains('__v_test_option_propagation'), c_code[fn_start..fn_end]
	// `v test` with an external C compiler builds `mymod` as a separate cached object,
	// which does not see the harness-only propagation globals.
	run := run_harness_compiler(v_bin, ['-cc', 'cc', 'test', root])
	assert run.exit_code == 0, run.output
	assert run.output.contains('1 passed, 1 total'), run.output
}

fn test_v_test_file_harness_measures_stats_durations() {
	run_only := os.getenv('VTEST_ONLY_FN')
	os.unsetenv('VTEST_ONLY_FN')
	defer {
		if run_only.len > 0 {
			os.setenv('VTEST_ONLY_FN', run_only, true)
		}
	}
	run := compile_and_run_with_stats(v_bin, 'harness_stats_duration', '_test.v', 'import time

fn test_wait() {
	time.sleep(25 * time.millisecond)
}
')
	assert run.exit_code == 0, run.output
	status_line := run.output.split_into_lines().filter(it.contains('main.test_wait()'))[0]
	assert !status_line.contains('0.000 ms'), run.output
	summary_line := run.output.split_into_lines().filter(it.contains('Summary for running V tests'))[0]
	assert !summary_line.contains('Elapsed time: 0 ms.'), run.output
	assert !summary_line.contains('Elapsed time: 0.000 ms.'), run.output
}

fn test_v_assertion_operands_run_once_and_stats_count_executed_assertions() {
	run_only := os.getenv('VTEST_ONLY_FN')
	os.unsetenv('VTEST_ONLY_FN')
	defer {
		if run_only.len > 0 {
			os.setenv('VTEST_ONLY_FN', run_only, true)
		}
	}
	failing_run := compile_and_run(v_bin, 'assert_operand_once', '_test.v', '
fn test_operand_once() {
	mut values := [1]
	assert values.pop() == 0
}
')
	assert failing_run.exit_code != 0
	assert failing_run.output.contains('Left value (len: 1): `1`'), failing_run.output

	stats_run := compile_and_run_with_stats(v_bin, 'assert_runtime_count', '_test.v', 'fn helper() {
	assert true
}

fn test_runtime_assertion_count() {
	for _ in 0 .. 3 {
		assert true
	}
	helper()
	if false {
		assert false
	}
}
')
	assert stats_run.exit_code == 0, stats_run.output
	status_line := stats_run.output.split_into_lines().filter(it.contains('main.test_runtime_assertion_count()'))[0]
	assert status_line.contains('4 asserts |'), stats_run.output
}

fn test_v_failing_assert_in_defer_emits_each_cleanup_once() {
	run_only := os.getenv('VTEST_ONLY_FN')
	os.unsetenv('VTEST_ONLY_FN')
	defer {
		if run_only.len > 0 {
			os.setenv('VTEST_ONLY_FN', run_only, true)
		}
	}
	run := compile_and_run(v_bin, 'assert_defer_cleanup_once', '_test.v', "fn test_deferred_assertion() {
	defer {
		println('earlier defer')
	}
	defer {
		assert false, 'deferred failure'
	}
	defer {
		println('later defer')
	}
}
")
	assert run.exit_code != 0
	assert run.output.contains('deferred failure'), run.output
	assert run.output.count('earlier defer') == 1, run.output
	assert run.output.count('later defer') == 1, run.output
}

fn test_v_failing_assert_in_function_defer_emits_each_cleanup_once() {
	run_only := os.getenv('VTEST_ONLY_FN')
	os.unsetenv('VTEST_ONLY_FN')
	defer {
		if run_only.len > 0 {
			os.setenv('VTEST_ONLY_FN', run_only, true)
		}
	}
	run := compile_and_run(v_bin, 'assert_function_defer_cleanup_once', '_test.v', "fn test_deferred_assertion() {
	{
		defer(fn) {
			println('earlier function defer')
		}
		defer(fn) {
			assert false, 'function deferred failure'
		}
		defer(fn) {
			println('later function defer')
		}
	}
}
")
	assert run.exit_code != 0
	assert run.output.contains('function deferred failure'), run.output
	assert run.output.count('earlier function defer') == 1, run.output
	assert run.output.count('later function defer') == 1, run.output
}

fn compile_project_and_run(compiler string, name string, files map[string]string) (os.Result, string) {
	root := write_project(name, files)
	return compile_project_root_and_run(compiler, name, root)
}

fn compile_project_root_and_run(compiler string, name string, root string) (os.Result, string) {
	bin_path := os.join_path(root, 'out')
	compile := run_harness_compiler(compiler, [root, '-b', 'c', '-o', bin_path])
	assert compile.exit_code == 0, '${name}: compile failed: ${compile.output}'
	run := os.exec([bin_path])
	c_code := os.read_file(bin_path + '.c') or { panic(err) }
	return run, c_code
}

fn compile_expect_failure(compiler string, name string, suffix string, src string) os.Result {
	return compile_expect_failure_flags(compiler, name, suffix, src, '')
}

fn compile_expect_failure_flags(compiler string, name string, suffix string, src string, flags string) os.Result {
	src_path := write_source(name, suffix, src)
	bin_path := os.join_path(harness_fixture_dir, 'v_${name}')
	c_path := bin_path + '.c'
	os.rm(c_path) or {}
	compile := run_harness_compiler(compiler, [
		...(os.split_args(flags) or { panic(err) }),
		src_path,
		'-b',
		'c',
		'-o',
		bin_path,
	])
	assert compile.exit_code != 0, '${name}: compile unexpectedly succeeded: ${compile.output}'
	assert !os.exists(c_path), '${name}: generated C despite harness input failure'
	return compile
}

fn test_v_test_run_only_matches_declared_module() {
	outer_run_only := os.getenv_opt('VTEST_ONLY_FN')
	os.unsetenv('VTEST_ONLY_FN')
	defer {
		if value := outer_run_only {
			os.setenv('VTEST_ONLY_FN', value, true)
		} else {
			os.unsetenv('VTEST_ONLY_FN')
		}
	}
	source := "module sample

fn test_one() {
	println('one')
}

fn test_two() {
	println('two')
}
"
	cli_run := compile_and_run_flags(v_bin, 'harness_module_run_only_cli', '_test.v', source,
		'-run-only sample.test_one')
	assert cli_run.exit_code == 0, cli_run.output
	assert cli_run.output.trim_space() == 'one', cli_run.output

	os.setenv('VTEST_ONLY_FN', 'sample.test_two', true)
	env_run := compile_and_run(v_bin, 'harness_module_run_only_env', '_test.v', source)
	assert env_run.exit_code == 0, env_run.output
	assert env_run.output.trim_space() == 'two', env_run.output
}

fn test_v_generates_minimal_test_file_harness() {
	order_src := "fn test_one() {
	println('one')
}

fn test_two() {
	println('two')
}
"
	order_c := gen_c(v_bin, 'harness_order', '_test.c.v', order_src)
	assert order_c.contains(harness_entry_point), order_c
	one_idx := order_c.index('test_one();') or { -1 }
	two_idx := order_c.index('test_two();') or { -1 }
	assert one_idx >= 0, order_c
	assert two_idx > one_idx, order_c
	order_run := compile_and_run(v_bin, 'harness_order_run', '_test.c.v', order_src)
	assert order_run.exit_code == 0, order_run.output
	assert order_run.output.trim_space() == 'one\ntwo'
	// Compiler builds enable the parallel generator by default, so this also covers what a
	// separate `-d parallel` build used to check.

	hooks_src := "fn testsuite_begin() {
	println('begin')
}

fn testsuite_end() {
	println('end')
}

fn before_each() {
	println('before')
}

fn after_each() {
	println('after')
}

fn test_option() ? {
	println('option')
	return
}

fn test_result() ! {
	println('result')
	return
}
"
	hooks_run := compile_and_run(v_bin, 'harness_hooks', '_test.v', hooks_src)
	assert hooks_run.exit_code == 0, hooks_run.output
	assert hooks_run.output.trim_space() == 'begin\nbefore\noption\nafter\nbefore\nresult\nafter\nend'

	result_fail := compile_and_run(v_bin, 'harness_result_fail', '_test.v', "fn test_fail() ! {
	return error('bad')
}
")
	assert result_fail.exit_code != 0
	assert result_fail.output.contains('fn test_fail failed propagation with error:'), result_fail.output

	result_fail_cleanup := compile_and_run(v_bin, 'harness_result_fail_cleanup', '_test.v', "fn testsuite_end() {
	println('end')
}

fn after_each() {
	println('after')
}

fn test_fail() ! {
	return error('bad')
}
")
	assert result_fail_cleanup.exit_code != 0
	assert result_fail_cleanup.output.contains('fn test_fail failed propagation with error:'), result_fail_cleanup.output
	assert result_fail_cleanup.output.contains('after')
	assert result_fail_cleanup.output.contains('end')

	option_fail := compile_and_run(v_bin, 'harness_option_fail', '_test.v', 'fn test_fail() ? {
	return none
}
')
	assert option_fail.exit_code != 0
	assert option_fail.output.contains('fn test_fail failed propagation with error:'), option_fail.output

	option_fail_cleanup := compile_and_run(v_bin, 'harness_option_fail_cleanup', '_test.v', "fn testsuite_end() {
	println('end')
}

fn after_each() {
	println('after')
}

fn test_fail() ? {
	return none
}
")
	assert option_fail_cleanup.exit_code != 0
	assert option_fail_cleanup.output.contains('fn test_fail failed propagation with error:'), option_fail_cleanup.output
	assert option_fail_cleanup.output.contains('after')
	assert option_fail_cleanup.output.contains('end')

	assert_fail := compile_and_run(v_bin, 'harness_assert_fail', '_test.v', 'fn test_fail() {
	assert false
}
')
	assert assert_fail.exit_code != 0
	// The failure is reported in the V test runner format (e814006e31).
	assert assert_fail.output.contains('v_harness_assert_fail_test.v:2: fn test_fail'), assert_fail.output
	assert assert_fail.output.contains('assert false'), assert_fail.output

	invalid_param := compile_expect_failure(v_bin, 'harness_invalid_param', '_test.v', 'fn test_bad(i int) {
}
')
	assert invalid_param.output.contains('invalid test signature'), invalid_param.output

	generic_test := compile_expect_failure(v_bin, 'harness_generic_test', '_test.v', 'fn test_generic[T]() {
}
')
	assert generic_test.output.contains('invalid test signature'), generic_test.output

	invalid_return := compile_expect_failure(v_bin, 'harness_invalid_return', '_test.v', 'fn test_bad() int {
	return 1
}
')
	assert invalid_return.output.contains('invalid test signature'), invalid_return.output

	same_module := compile_and_run(v_bin, 'harness_same_module', '_test.v', "module sample

fn test_one() {
	println('sample test')
}
")
	assert same_module.exit_code == 0, same_module.output
	assert same_module.output.trim_space() == 'sample test', same_module.output

	backend_qualified_module := compile_and_run(v_bin, 'harness_backend_qualified_module',
		'_test.c.v', "module sample

fn test_one() {
	println('backend-qualified test')
}
")
	assert backend_qualified_module.exit_code == 0, backend_qualified_module.output
	assert backend_qualified_module.output.trim_space() == 'backend-qualified test', backend_qualified_module.output

	result_hook := compile_expect_failure(v_bin, 'harness_result_hook', '_test.v', 'fn before_each() ! {
	return
}

fn test_one() {
}
')
	assert result_hook.output.contains('invalid test hook signature'), result_hook.output

	generic_hook := compile_expect_failure(v_bin, 'harness_generic_hook', '_test.v', 'fn before_each[T]() {
}

fn test_one() {
}
')
	assert generic_hook.output.contains('invalid test hook signature'), generic_hook.output

	option_hook := compile_expect_failure(v_bin, 'harness_option_hook', '_test.v', 'fn after_each() ? {
	return
}

fn test_one() {
}
')
	assert option_hook.output.contains('invalid test hook signature'), option_hook.output

	ordinary_c := gen_c(v_bin, 'harness_plain_file', '.v', "fn test_lonely() {
	println('lonely')
}
")
	assert ordinary_c.contains(harness_entry_point), ordinary_c
	assert !ordinary_c.contains('test_lonely();'), ordinary_c
}

fn test_v_wrapped_assertion_failures_return_to_harness() {
	run_only := os.getenv('VTEST_ONLY_FN')
	os.unsetenv('VTEST_ONLY_FN')
	defer {
		if run_only.len > 0 {
			os.setenv('VTEST_ONLY_FN', run_only, true)
		}
	}
	wrapped_assert_fail := compile_and_run(v_bin, 'harness_wrapped_assert_fail', '_test.v', "fn after_each() {
	println('after')
}

fn testsuite_end() {
	println('end')
}

fn test_result_assert_fail() ! {
	println('result')
	assert false
}

fn test_option_assert_fail() ? {
	println('option')
	assert false
}

fn test_after_failures() {
	println('next')
}
")
	assert wrapped_assert_fail.exit_code != 0
	assert wrapped_assert_fail.output.contains('result')
	assert wrapped_assert_fail.output.contains('option')
	assert wrapped_assert_fail.output.contains('next')
	assert wrapped_assert_fail.output.split_into_lines().count(it == 'after') == 3, wrapped_assert_fail.output
	assert wrapped_assert_fail.output.contains('end')
}

fn test_v_test_hook_assertion_failures_return_to_harness() {
	run_only := os.getenv('VTEST_ONLY_FN')
	os.unsetenv('VTEST_ONLY_FN')
	defer {
		if run_only.len > 0 {
			os.setenv('VTEST_ONLY_FN', run_only, true)
		}
	}
	helper_fail := compile_and_run_with_stats(v_bin, 'harness_helper_assert_fail', '_test.v', "fn fail_helper() {
	println('HELPER_MARKER')
	assert false
}

fn after_each() {
	println('AFTER_MARKER')
}

fn testsuite_end() {
	println('END_MARKER')
}

fn test_one() {
	fail_helper()
	println('UNREACHABLE_MARKER')
}

fn test_two() {
	println('NEXT_MARKER')
}
")
	assert helper_fail.exit_code != 0
	assert helper_fail.output.contains('HELPER_MARKER'), helper_fail.output
	assert !helper_fail.output.contains('UNREACHABLE_MARKER'), helper_fail.output
	assert helper_fail.output.contains('NEXT_MARKER'), helper_fail.output
	assert helper_fail.output.count('AFTER_MARKER') == 2, helper_fail.output
	assert helper_fail.output.contains('END_MARKER'), helper_fail.output
	assert helper_fail.output.contains('1 failed, 1 passed, 2 total'), helper_fail.output

	before_fail := compile_and_run_with_stats(v_bin, 'harness_before_each_assert_fail', '_test.v', "fn fail_before_helper() {
	assert false
}

fn before_each() {
	println('BEFORE_MARKER')
	fail_before_helper()
}

fn after_each() {
	println('AFTER_MARKER')
}

fn testsuite_end() {
	println('END_MARKER')
}

fn test_one() {
	println('TEST_ONE_MARKER')
}

fn test_two() {
	println('TEST_TWO_MARKER')
}
")
	assert before_fail.exit_code != 0
	assert before_fail.output.count('BEFORE_MARKER') == 2, before_fail.output
	assert before_fail.output.count('AFTER_MARKER') == 2, before_fail.output
	assert !before_fail.output.contains('TEST_ONE_MARKER'), before_fail.output
	assert !before_fail.output.contains('TEST_TWO_MARKER'), before_fail.output
	assert before_fail.output.contains('END_MARKER'), before_fail.output
	assert before_fail.output.contains('2 failed, 0 passed, 2 total'), before_fail.output

	after_fail := compile_and_run_with_stats(v_bin, 'harness_after_each_assert_fail', '_test.v', "fn after_each() {
	println('AFTER_MARKER')
	assert false
}

fn testsuite_end() {
	println('END_MARKER')
}

fn test_one() {
	println('TEST_ONE_MARKER')
}

fn test_two() {
	println('TEST_TWO_MARKER')
}
")
	assert after_fail.exit_code != 0
	assert after_fail.output.count('AFTER_MARKER') == 2, after_fail.output
	assert after_fail.output.contains('TEST_ONE_MARKER'), after_fail.output
	assert after_fail.output.contains('TEST_TWO_MARKER'), after_fail.output
	assert after_fail.output.contains('END_MARKER'), after_fail.output
	assert after_fail.output.contains('2 failed, 0 passed, 2 total'), after_fail.output
}

fn test_v_test_file_harness_rejects_top_level_stmt() {
	// The statement follows the test function: a statement before a definition is already
	// rejected by the parser, as in V1 ('all definitions must occur before code in script
	// mode', 50b5ce9d18), before the test harness sees the file.
	src := "fn test_one() {
	println('test')
}

println('top')
"
	invalid := compile_expect_failure(v_bin, 'harness_top_level_and_test', '_test.v', src)
	assert invalid.output.contains('executable top-level statements are not supported in test files'), invalid.output
}

fn test_v_test_file_harness_owns_entrypoint_over_user_main() {
	src := "fn main() {
	println('user-main')
}

fn test_one() {
	println('test')
}
"
	c_code := gen_c(v_bin, 'harness_user_main', '_test.v', src)
	assert c_code.count(harness_entry_point) == 1, c_code
	assert c_code.contains('test_one();'), c_code
	run := compile_and_run(v_bin, 'harness_user_main_run', '_test.v', src)
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'test'
}

fn test_v_test_file_harness_keeps_user_main_callable() {
	src := "fn main() {
	println('user-main')
}

fn test_call_main() {
	main()
}
"
	c_code := gen_c(v_bin, 'harness_user_main_callable', '_test.v', src)
	assert c_code.count(harness_entry_point) == 1, c_code
	assert c_code.contains('main__user_main'), c_code
	assert c_code.contains('main__user_main();'), c_code
	assert c_code.contains('test_call_main();'), c_code
	run := compile_and_run(v_bin, 'harness_user_main_callable_run', '_test.v', src)
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'user-main'
}

fn test_v_test_file_harness_forward_declares_user_main() {
	src := "fn test_call_main() {
	main()
}

fn main() {
	println('late-main')
}
"
	c_code := gen_c(v_bin, 'harness_user_main_forward', '_test.v', src)
	assert c_code.count(harness_entry_point) == 1, c_code
	proto_idx := c_code.index('void main__user_main(void);') or { -1 }
	test_idx := c_code.index('void test_call_main(void) {') or { -1 }
	assert proto_idx >= 0, c_code
	assert test_idx > proto_idx, c_code
	assert c_code.contains('main__user_main();'), c_code
	run := compile_and_run(v_bin, 'harness_user_main_forward_run', '_test.v', src)
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'late-main'
}

fn test_v_test_file_harness_renames_user_main_without_collision() {
	src := "fn main__user_main() {
	println('collision')
}

fn main() {
	println('user-main')
}

fn test_call_both() {
	main__user_main()
	main()
}
"
	c_code := gen_c(v_bin, 'harness_user_main_collision', '_test.v', src)
	assert c_code.count(harness_entry_point) == 1, c_code
	assert c_code.contains('void main__user_main('), c_code
	assert c_code.contains('void main__user_main_1('), c_code
	assert c_code.contains('main__user_main();'), c_code
	assert c_code.contains('main__user_main_1();'), c_code
	run := compile_and_run(v_bin, 'harness_user_main_collision_run', '_test.v', src)
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'collision\nuser-main'
}

fn test_v_test_file_harness_renames_user_main_fn_value() {
	src := "fn main() {
	println('user-main')
}

fn test_fn_value_main() {
	f := main
	f()
}
"
	c_code := gen_c(v_bin, 'harness_user_main_fn_value', '_test.v', src)
	assert c_code.count(harness_entry_point) == 1, c_code
	assert c_code.contains('main__user_main'), c_code
	assert c_code.contains('test_fn_value_main();'), c_code
	assert !c_code.contains('= main;'), c_code
	run := compile_and_run(v_bin, 'harness_user_main_fn_value_run', '_test.v', src)
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'user-main'
}

fn test_v_test_file_harness_renames_user_main_fn_arg() {
	src := "fn takes(cb fn ()) {
	cb()
}

fn main() {
	println('user-main')
}

fn test_fn_arg_main() {
	takes(main)
}
"
	c_code := gen_c(v_bin, 'harness_user_main_fn_arg', '_test.v', src)
	assert c_code.count(harness_entry_point) == 1, c_code
	assert c_code.contains('takes(main__user_main);'), c_code
	assert !c_code.contains('takes(main);'), c_code
	run := compile_and_run(v_bin, 'harness_user_main_fn_arg_run', '_test.v', src)
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'user-main'
}

fn test_v_test_file_harness_does_not_rename_shadowed_main_fn_value_call() {
	src := "fn call_shadowed(main fn ()) {
	main()
}

fn local_cb() {
	println('local-cb')
}

fn main() {
	println('user-main')
}

fn test_shadowed_main() {
	call_shadowed(local_cb)
}
"
	c_code := gen_c(v_bin, 'harness_shadowed_main_fn_value_call', '_test.v', src)
	assert c_code.count(harness_entry_point) == 1, c_code
	assert c_code.contains('main();'), c_code
	assert !c_code.contains('main__user_main();'), c_code
	run := compile_and_run(v_bin, 'harness_shadowed_main_fn_value_call_run', '_test.v', src)
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'local-cb'
}

fn test_v_test_file_harness_finds_top_level_comptime_block_tests() {
	src := "$if v_nested_harness ? {
	fn before_each() {
		println('before')
	}

	fn test_nested() {
		println('nested')
	}
}
"
	c_code := gen_c_flags(v_bin, 'harness_nested_block', '_test.v', src, '-d v_nested_harness')
	assert c_code.contains('before_each();'), c_code
	assert c_code.contains('test_nested();'), c_code
	run := compile_and_run_flags(v_bin, 'harness_nested_block_run', '_test.v', src,
		'-d v_nested_harness')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'before\nnested'

	invalid := compile_expect_failure_flags(v_bin, 'harness_nested_invalid', '_test.v', '$if v_nested_harness ? {
	fn test_bad(i int) {
	}
}
',
		'-d v_nested_harness')
	assert invalid.output.contains('invalid test signature'), invalid.output

	invalid_generic := compile_expect_failure_flags(v_bin, 'harness_nested_generic_invalid',
		'_test.v', '$if v_nested_harness ? {
	fn before_each[T]() {
	}

	fn test_nested[T]() {
	}
}
',
		'-d v_nested_harness')
	assert invalid_generic.output.contains('invalid test hook signature'), invalid_generic.output
	assert invalid_generic.output.contains('invalid test signature'), invalid_generic.output
}

fn test_v_top_level_main_preserves_file_import_alias_context() {
	run, c_code := compile_project_and_run(v_bin, 'harness_file_alias_context', {
		'v.mod':      'Module { name: "alias_context" }
'
		'a/a.v':      'module a

pub fn value() int {
	return 11
}
'
		'b/b.v':      'module b

pub fn value() int {
	return 22
}
'
		'aa_alias.v': 'module main

import a as m

a_value := m.value()
println(int_str(a_value))
'
		'zz_alias.v': 'module main

import b as m

b_value := m.value()
println(int_str(b_value))
'
	})
	assert run.exit_code == 0, run.output
	lines := run.output.trim_space().split_into_lines()
	assert lines.len == 2, run.output
	assert '11' in lines, run.output
	assert '22' in lines, run.output
	assert c_code.contains('a__value()'), c_code
	assert c_code.contains('b__value()'), c_code
}

fn test_v_top_level_match_lowers_before_cgen_main() {
	run := compile_and_run(v_bin, 'harness_top_level_match', '.v', "x := match 2 {
	2 {
		7
	}
	else {
		3
	}
}
println(int_str(x))
match 2 {
	2 {
		println('two')
	}
	else {}
}
")
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '7\ntwo'
}

fn test_v_top_level_defer_runs_after_synthetic_main_body() {
	run := compile_and_run(v_bin, 'harness_top_level_defer', '.v', "fn deferred_msg() string {
	return 'deferred'
}

defer {
	println(deferred_msg())
}

println('body')
")
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'body\ndeferred'
}
