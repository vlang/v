import os

fn test_autofree_flag_enum_method_with_same_named_function() {
	root := os.join_path(os.vtmp_dir(), 'autofree_flag_enum_method_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, "import strings

fn set(n int) !bool {
	if n < 0 {
		return error('negative')
	}
	return true
}

fn main() {
	assert set(1)!
	mut sb := strings.new_builder(4)
	sb.write_string('abc')
	assert sb.str() == 'abc'
}
")!
	out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
		'-no-parallel', 'run', source])
	assert out.exit_code == 0, out.output
}
