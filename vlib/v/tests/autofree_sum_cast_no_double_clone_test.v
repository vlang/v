import os

// Casting a sum-type parameter to an outer sum type and storing the result in a
// local must clone the payload once, not twice.
const autofree_sum_cast_no_double_clone_source = 'module main

struct Name {
	text string
}

struct Other {}

type Inner = Name | Other

type Outer = Inner | int

fn wrap(i Inner) int {
	o := Outer(i)
	return if o is Inner { 1 } else { 0 }
}

fn main() {
	n := Inner(Name{5.str()})
	println(wrap(n))
}
'

fn test_autofree_sum_cast_no_double_clone() {
	root := os.join_path(os.vtmp_dir(), 'autofree_sum_cast_clone_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_sum_cast_no_double_clone_source) or { panic(err) }
	base := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree', '-gc',
		'none']
	mut args := base.clone()
	args << ['run', source]
	out := os.exec(args)
	assert out.exit_code == 0, out.output
	assert out.output.trim_space() == '1', out.output
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		mut asan_args := base.clone()
		asan_args << ['-cc', 'clang', '-cflags', '-fsanitize=address -g', 'run', source]
		asan := os.exec(asan_args)
		assert asan.exit_code == 0, asan.output
		assert asan.output.trim_space() == '1', asan.output
	}
}
