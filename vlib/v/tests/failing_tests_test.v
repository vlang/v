import os
import v.cmdexec

const assert_failed_defer_cleanup_path = os.join_path(os.vtmp_dir(),
	'v_assert_failed_defer_cleanup_test.txt')
const assert_failed_deferred_file_close_path = os.join_path(os.vtmp_dir(),
	'v_assert_failed_deferred_file_close_test.txt')

fn vroot_path(relpath string) string {
	return os.real_path(os.join_path(@VMODROOT, relpath))
}

fn vexecute(relpath string) os.Result {
	vexe := @VEXE
	return cmdexec.run_in_merged_with_env(vexe, ['-test-runner', 'normal', vroot_path(relpath)], '', {
		'VCOLORS': 'never'
	})
}

fn deferred_file_flush_line(i int) string {
	return '第${i:03}: {"code":200,"msg":"数据请求成功","word":"possible","meaning":"可能的；合适的","url":"https://dict.example/api?word=possible"}'
}

fn deferred_file_flush_expected() string {
	line_sep := $if windows { '\r\n' } $else { '\n' }
	mut lines := []string{cap: 160}
	for i in 0 .. 160 {
		lines << deferred_file_flush_line(i)
	}
	return lines.join(line_sep) + line_sep
}

fn test_assertions_and_result_propagation_report_failures() {
	res := vexecute('vlib/v/tests/testdata/failure_diagnostics_test.v')
	assert res.exit_code == 1, res.output
	assert res.output.contains('failure_diagnostics_test.v:11: fn test_assert_offsetof')
	assert res.output.contains('failure_diagnostics_test.v:15: fn test_assert_sizeof')
	assert res.output.contains('failure_diagnostics_test.v:50: fn test_example failed propagation with error: failing test with return, err: oh no')
	assert res.output.contains('failure_diagnostics_test.v:56: fn test_example_2 failed propagation with error: oh no')
	for expression in [
		'assert __offsetof(Abc, y) == 1',
		'assert sizeof(Abc) == sizeof(Xyz)',
		"assert 'sizeof(AssertSourceType)' == 'sizeof(int)'",
		"assert '__offsetof(AssertSourceType, value)' == 'offsetof(AssertSourceType, value)'",
		'assert sizeof(&AssertSourceType) == 0',
		'assert sizeof([2]AssertSourceType) == 0',
	] {
		assert res.output.contains(expression), res.output
	}
}

fn test_assert_failure_runs_scoped_cleanup_and_flushes_files() {
	defer {
		os.rm(assert_failed_defer_cleanup_path) or {}
		os.rm(assert_failed_deferred_file_close_path) or {}
	}
	os.rm(assert_failed_defer_cleanup_path) or {}
	os.rm(assert_failed_deferred_file_close_path) or {}
	res := vexecute('vlib/v/tests/testdata/assert_with_scoped_defer_cleanup_failing_test.v')
	assert res.exit_code == 1, res.output
	assert res.output.contains('assert_with_scoped_defer_cleanup_failing_test.v'), res.output
	assert res.output.contains('assert false'), res.output
	assert res.output.contains('fn test_scoped_defer_cleanup_runs_on_assert_failure'), res.output
	assert res.output.contains('fn test_deferred_file_close_flushes_on_assert_failure'), res.output
	assert !os.exists(assert_failed_defer_cleanup_path)
	content := os.read_file(assert_failed_deferred_file_close_path)!
	assert content == deferred_file_flush_expected()
}

fn lazy_assert_failure_source(entry string) string {
	return 'fn failure_message(mut calls []int) string {
	calls[0]++
	println("message calls: " + calls[0].str())
	return "message payload"
}

fn ${entry}() {
	mut calls := [0]
	assert false, "failure: \${failure_message(mut calls)}"
}
'
}

fn assert_lazy_message(output string) {
	assert output.split_into_lines().filter(it.starts_with('message calls: ')) == ['message calls: 1'], output
	assert output.contains('failure: message payload'), output
}

fn test_failing_assert_evaluates_and_prints_message_once() {
	source := os.join_path(os.vtmp_dir(), 'assert_lazy_failure_${os.getpid()}.v')
	defer {
		os.rm(source) or {}
	}
	os.write_file(source, lazy_assert_failure_source('main'))!
	result := os.exec([@VEXE, '-nocache', '-gc', 'none', '-cc', @CCOMPILER, 'run', source])
	assert result.exit_code != 0, result.output
	assert_lazy_message(result.output)
}

fn test_run_only_reports_filtered_failures() {
	test_path := os.join_path(os.vtmp_dir(), 'issue_22778_run_only_${os.getpid()}_test.v')
	defer {
		os.rm(test_path) or {}
	}
	test_source := 'fn test_ok() {
	println("unselected test ran")
	assert true
}

' + lazy_assert_failure_source('test_fail')
	os.write_file(test_path, test_source)!
	res :=
		cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-gc', 'none', '-cc', @CCOMPILER,
			'-test-runner', 'normal', '-run-only', 'test_fail', 'run', test_path], '', {
			'VCOLORS': 'never'
		})
	assert res.exit_code == 1, res.output
	assert res.output.contains('fn test_fail'), res.output
	assert !res.output.contains('fn test_ok'), res.output
	assert !res.output.contains('unselected test ran'), res.output
	assert_lazy_message(res.output)
}

fn test_before_each_and_after_each_run_around_each_test() {
	test_path := os.join_path(os.vtmp_dir(), 'issue_19699_${os.getpid()}_test.v')
	log_path := os.join_path(os.vtmp_dir(), 'issue_19699_${os.getpid()}.log')
	defer {
		os.rm(test_path) or {}
		os.rm(log_path) or {}
	}
	test_source := [
		'import os',
		'',
		"const issue_19699_log_path = os.getenv('V_ISSUE_19699_LOG_PATH')",
		'',
		'fn append_log(line string) {',
		'	mut entries := os.read_lines(issue_19699_log_path) or { []string{} }',
		'	entries << line',
		"	os.write_file(issue_19699_log_path, entries.join_lines() + '\\n') or { panic(err) }",
		'}',
		'',
		"fn testsuite_begin() { append_log('testsuite_begin') }",
		"fn before_each() { append_log('before_each') }",
		"fn after_each() { append_log('after_each') }",
		"fn test_one() { append_log('test_one') }",
		"fn test_two() { append_log('test_two') }",
		"fn testsuite_end() { append_log('testsuite_end') }",
	].join_lines()
	os.write_file(test_path, test_source)!
	os.rm(log_path) or {}
	res := cmdexec.run_in_merged_with_env(@VEXE, ['-test-runner', 'normal', test_path], '', {
		'VCOLORS':                'never'
		'V_ISSUE_19699_LOG_PATH': log_path
	})
	assert res.exit_code == 0, res.output
	log_lines := os.read_lines(log_path)!
	assert log_lines == [
		'testsuite_begin',
		'before_each',
		'test_one',
		'after_each',
		'before_each',
		'test_two',
		'after_each',
		'testsuite_end',
	]
}

fn test_windows_c_system_info_is_undefined_on_non_windows() {
	$if windows {
		return
	}
	source_path := os.join_path(os.vtmp_dir(), 'issue_25821_${os.getpid()}.v')
	source := [
		'module main',
		'fn main() {',
		'	x := C.SYSTEM_INFO{}',
		'	dump(x)',
		'}',
	].join_lines()
	os.write_file(source_path, source)!
	defer {
		os.rm(source_path) or {}
	}
	res := cmdexec.run_in_merged_with_env(@VEXE, [source_path], '', {
		'VCOLORS': 'never'
	})
	assert res.exit_code != 0, res.output
	assert res.output.contains('unknown type `C.SYSTEM_INFO`'), res.output
	assert !res.output.contains('C compilation error'), res.output
	assert !res.output.contains('builder error'), res.output
}
