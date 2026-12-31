import os
import v.compiler_tests.testdir

fn test_single_quoted_strings_after_logical_and() {
	dir := testdir.create('string_after_logical_and')!
	defer { os.rmdir_all(dir) or {} }
	src := os.join_path(dir, 'main.v')
	os.write_file(src, "fn main() {
	p := ['a b', 'c d']
	ok := p.len > 0 && 'c d' in p
	assert ok
	assert 'a b' in p && 'c d' in p
	assert !('ab' in p && 'c d' in p)
	assert 'a b' in p && 'cd' !in p
	assert 'a b' in p || 'c d' in p
	assert ('a b' in p) && 'c d' in p
	assert true && 'c d'.len > 0
	println(ok)
}
")!
	result := os.exec([@VEXE, 'run', src])
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == 'true'
}
