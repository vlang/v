import os
import v.cmdexec

fn failure_fixture_flags() []string {
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang' || asan_glibc {
			// Keep the inferred define order to share the module cache.
			return ['-glibc']
		}
	}
	return []string{}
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

fn test_failures_report_diagnostics_and_run_deferred_cleanup() {
	workspace := os.join_path(os.vtmp_dir(), 'failure_diagnostics_${os.getpid()}')
	os.mkdir(workspace)!
	defer {
		os.rmdir_all(workspace) or {}
	}
	cleanup_path := os.join_path(workspace, 'v_assert_failed_defer_cleanup_test.txt')
	deferred_file_close_path := os.join_path(workspace, 'v_assert_failed_deferred_file_close_test.txt')
	hook_log := os.join_path(workspace, 'hooks.log')
	fixture := os.real_path(os.join_path(@VMODROOT, 'vlib/v/tests/testdata/failure_diagnostics_test.v'))
	mut flags := failure_fixture_flags()
	$if linux {
		job := os.getenv('GITHUB_JOB')
		if job in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] {
			// Use the shard's no-GC mode when testing diagnostics and deferred cleanup.
			flags << ['-gc', 'none']
		}
		if job == 'sanitize-memory-clang' {
			flags << ['-d', 'no_segfault_handler']
		}
	}
	// Run the full fixture so the diagnostics and hook order can be checked together.
	res := cmdexec.run_in_merged_with_env(@VEXE, [...flags, '-test-runner', 'normal', fixture], '', {
		'VCOLORS':                        'never'
		'VTMP':                           workspace
		'VTEST_ONLY_FN':                  ''
		'V_FAILURE_DIAGNOSTICS_DIR':      workspace
		'V_FAILURE_DIAGNOSTICS_HOOK_LOG': hook_log
	})
	assert res.exit_code == 1, res.output
	for diagnostic in [
		'21: fn test_assert_offsetof',
		'25: fn test_assert_sizeof',
		'60: fn test_example failed propagation with error: failing test with return, err: oh no',
		'66: fn test_example_2 failed propagation with error: oh no',
		'81: fn test_scoped_defer_cleanup_runs_on_assert_failure',
		'93: fn test_deferred_file_close_flushes_on_assert_failure',
	] {
		assert res.output.contains('failure_diagnostics_test.v:${diagnostic}'), res.output
	}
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
	assert res.output.contains('assert false'), res.output
	assert !os.exists(cleanup_path)
	content := os.read_file(deferred_file_close_path)!
	assert content == deferred_file_flush_expected()

	hooks := os.read_lines(hook_log)!
	assert hooks.len > 0
	assert hooks.first() == 'testsuite_begin'
	assert hooks.last() == 'testsuite_end'
	assert hooks.filter(it == 'test_hook_order_one' || it == 'test_hook_order_two') == [
		'test_hook_order_one',
		'test_hook_order_two',
	]
	first := hooks.index('test_hook_order_one')
	assert first > 0 && first + 5 <= hooks.len
	assert hooks[first - 1..first + 5] == [
		'before_each',
		'test_hook_order_one',
		'after_each',
		'before_each',
		'test_hook_order_two',
		'after_each',
	]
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

fn lazy_failure_fixture_flags() []string {
	mut flags := [...failure_fixture_flags(), '-nocache', '-gc', 'none', '-cc', @CCOMPILER]
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			// These probes fail by assertion and exercise the diagnostic output.
			flags << ['-d', 'no_segfault_handler']
		}
	}
	return flags
}

fn test_failing_assert_evaluates_and_prints_message_once() {
	source := os.join_path(os.vtmp_dir(), 'assert_lazy_failure_${os.getpid()}.v')
	defer {
		os.rm(source) or {}
	}
	os.write_file(source, lazy_assert_failure_source('main'))!
	result := os.exec([@VEXE, ...lazy_failure_fixture_flags(), 'run', source])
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
	res := cmdexec.run_in_merged_with_env(@VEXE, [...lazy_failure_fixture_flags(), '-test-runner',
		'normal', '-run-only', 'test_fail', 'run', test_path], '', {
		'VCOLORS': 'never'
	})
	assert res.exit_code == 1, res.output
	assert res.output.contains('fn test_fail'), res.output
	assert !res.output.contains('fn test_ok'), res.output
	assert !res.output.contains('unselected test ran'), res.output
	assert_lazy_message(res.output)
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
	mut flags := failure_fixture_flags()
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			// The checker diagnostic does not need the default GC runtime.
			flags << ['-gc', 'none']
		}
	}
	res := cmdexec.run_in_merged_with_env(@VEXE, [...flags, source_path], '', {
		'VCOLORS': 'never'
	})
	assert res.exit_code != 0, res.output
	assert res.output.contains('unknown type `C.SYSTEM_INFO`'), res.output
	assert !res.output.contains('C compilation error'), res.output
	assert !res.output.contains('builder error'), res.output
}
