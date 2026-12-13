import os
import v.cmdexec

const vexe = @VEXE

fn testsuite_begin() {
	// The flags of the runner are not those of the programs built here.
	os.unsetenv('VFLAGS')
}

fn run_prod_test(root string, source string) !os.Result {
	path := os.join_path(root, 'prod_test.v')
	os.write_file(path, source)!
	return cmdexec.run(vexe, ['-prod', '-no-prod-options', '-gc', 'none', 'run', path])
}

// `-prod` removes the asserts of programs, but those of test files are what the tests are for.
fn test_prod_tests_keep_their_asserts() ! {
	root := os.join_path(os.vtmp_dir(), 'prod_test_asserts_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'dep'))!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'prod_asserts' }\n")!
	os.write_file(os.join_path(root, 'dep', 'dep.v'), 'module dep

// half returns the half of an even number.
pub fn half(n int) int {
	assert n % 2 == 0
	return n / 2
}
')!
	passed := run_prod_test(root, "import dep

fn add(mut values []int) bool {
	values << 1
	return true
}

fn test_an_assert_is_evaluated() {
	mut values := []int{}
	assert add(mut values)
	println('values: \${values.len}')
	// The assert of the module is removed.
	assert dep.half(3) == 1
}
")!
	assert passed.exit_code == 0, passed.output
	assert passed.output.contains('values: 1'), passed.output

	failed := run_prod_test(root, "fn test_a_failed_assert_fails_the_test() {
	got := 'x'.repeat(3)
	assert got == 'yyy'
}
")!
	assert failed.exit_code != 0, failed.output
	assert failed.output.contains("assert got == 'yyy'"), failed.output
	assert failed.output.contains('Left value (len: 3): `xxx`'), failed.output

	program := os.join_path(root, 'program.v')
	os.write_file(program, "fn main() {
	assert 1 > 2
	println('finished')
}
")!
	run := cmdexec.run(vexe, ['-prod', '-no-prod-options', '-gc', 'none', 'run', program])
	assert run.exit_code == 0, run.output
	assert run.output.contains('finished'), run.output
}
