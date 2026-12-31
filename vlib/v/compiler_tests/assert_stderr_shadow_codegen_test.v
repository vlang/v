import os
import v.compiler_tests.testdir

// test_assert_with_stderr_local_codegen validates assert emission when a local
// variable would shadow platform stderr macros in generated C.
fn test_assert_with_stderr_local_codegen() {
	dir := testdir.create('v_assert_stderr_shadow')!
	defer {
		os.rmdir_all(dir) or {}
	}
	src := os.join_path(dir, 'main.v')
	bin := os.join_path(dir, 'app')
	os.write_file(src, "fn main() {\n\tstderr := ''\n\tassert stderr == ''\n}\n")!
	result := os.exec([@VEXE, src, '-o', bin])
	assert result.exit_code == 0, result.output
}
