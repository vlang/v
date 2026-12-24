import os

// A callee that copies every element of an array parameter into its own local
// array keeps none of the argument's storage, so the caller frees the literal.
const autofree_array_literal_copied_elements_source = 'module main

fn total(names []string) int {
	mut found := []string{}
	for name in names {
		found << name
	}
	return found.len
}

fn main() {
	println(total([10.str(), 20.str()]))
}
'

fn test_autofree_array_literal_copied_elements() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_literal_copied_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_array_literal_copied_elements_source) or { panic(err) }
	base := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree', '-gc',
		'none']
	mut args := base.clone()
	args << ['run', source]
	out := os.exec(args)
	assert out.exit_code == 0, out.output
	assert out.output.trim_space() == '2', out.output
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		mut asan_args := base.clone()
		asan_args << ['-cc', 'clang', '-cflags', '-fsanitize=address -g', 'run', source]
		asan := os.exec(asan_args)
		assert asan.exit_code == 0, asan.output
		assert asan.output.trim_space() == '2', asan.output
	}
}
