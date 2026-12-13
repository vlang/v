import os

const cleanup_path = os.join_path(artifact_dir(), 'v_assert_failed_defer_cleanup_test.txt')
const deferred_file_close_path = os.join_path(artifact_dir(),
	'v_assert_failed_deferred_file_close_test.txt')

fn deferred_file_close_line(i int) string {
	return '第${i:03}: {"code":200,"msg":"数据请求成功","word":"possible","meaning":"可能的；合适的","url":"https://dict.example/api?word=possible"}'
}

struct Abc {
	x [20]int
	y [30]int
}

struct Xyz {
	x int = 5
}

fn test_assert_offsetof() {
	assert __offsetof(Abc, y) == 1
}

fn test_assert_sizeof() {
	assert sizeof(Abc) == sizeof(Xyz)
}

struct AssertSourceType {
	value int
}

fn test_assert_sizeof_literal() {
	assert 'sizeof(AssertSourceType)' == 'sizeof(int)'
}

fn test_assert_offsetof_literal() {
	assert '__offsetof(AssertSourceType, value)' == 'offsetof(AssertSourceType, value)'
}

fn test_assert_pointer_sizeof() {
	assert sizeof(&AssertSourceType) == 0
}

fn test_assert_fixed_array_sizeof() {
	assert sizeof([2]AssertSourceType) == 0
}

fn example() ! {
	return error('oh no')
}

fn test_simple() {
	assert true
	assert true
}

fn test_example() ! {
	assert true
	assert true
	example() or { return error('failing test with return, err: ${err}') }
}

fn test_example_2() {
	assert true
	assert true
	example()!
}

fn testsuite_begin() {
	os.rm(cleanup_path) or {}
	os.rm(deferred_file_close_path) or {}
	append_hook_log('testsuite_begin')
}

fn test_scoped_defer_cleanup_runs_on_assert_failure() {
	{
		os.write_file(cleanup_path, 'temporary file') or { panic(err) }
		defer {
			os.rm(cleanup_path) or {}
		}
		assert false
	}
}

fn test_deferred_file_close_flushes_on_assert_failure() {
	mut f := os.open_file(deferred_file_close_path, 'w+', 0o666)!
	defer {
		f.close()
	}
	for i in 0 .. 160 {
		f.writeln(deferred_file_close_line(i))!
	}
	assert false
}

fn append_hook_log(entry string) {
	path := os.getenv('V_FAILURE_DIAGNOSTICS_HOOK_LOG')
	if path == '' {
		return
	}
	mut file := os.open_append(path) or { panic(err) }
	defer { file.close() }
	file.writeln(entry) or { panic(err) }
}

fn before_each() {
	append_hook_log('before_each')
}

fn after_each() {
	append_hook_log('after_each')
}

fn test_hook_order_one() {
	append_hook_log('test_hook_order_one')
}

fn test_hook_order_two() {
	append_hook_log('test_hook_order_two')
}

fn testsuite_end() {
	append_hook_log('testsuite_end')
}

fn artifact_dir() string {
	// The child test runs in a temporary session that the runner removes on exit.
	// The parent needs to read these artifacts after that cleanup.
	dir := os.getenv('V_FAILURE_DIAGNOSTICS_DIR')
	return if dir.len > 0 { dir } else { os.vtmp_dir() }
}
