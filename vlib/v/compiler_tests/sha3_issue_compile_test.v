import os
import v.compiler_tests.testdir

// test_sha3_issue_26961_compile validates that v3 can compile the sha3 benchmark
// program from https://github.com/vlang/v/issues/26961 .
fn test_sha3_issue_26961_compile() {
	root := testdir.create('v_sha3_issue_26961')!
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(root, 'v_sha3_issue_26961.v')
	bin := os.join_path(root, 'app' + $if windows { '.exe' } $else { '' })
	os.write_file(src, 'import crypto.sha3
import time

fn main() {
	a := []u8{len: 10_000_000}
	t1 := time.now()
	_ := sha3.sum512(a)
	println(time.since(t1))
}
') or {
		panic(err)
	}

	compile := os.exec([@VEXE, src, '-b', 'c', '-o', bin])
	assert compile.exit_code == 0, compile.output
	assert os.exists(bin), compile.output
}
