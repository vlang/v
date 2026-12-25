import os

// A function that returns an element of an array parameter through `!` under
// -autofree must return an independent copy, so the caller's free of the result
// and of the array cannot free the same string twice.
const autofree_returned_array_element_result_source = "module main

import os

struct Val {
	names []string
}

fn first(names []string) !string {
	return names[0]!
}

fn first_generic[T](x []T) !T {
	return x[0]
}

fn main() {
	v := Val{names: ['e'.repeat(os.args.len + 4)]}
	t := first(v.names) or { panic(err) }
	println(t)
	println(v.names)
	b := Val{names: ['f'.repeat(os.args.len + 4)]}
	u := first_generic[string](b.names) or { panic(err) }
	println(u)
	println(b.names)
}
"

fn test_autofree_returned_array_element_result() {
	root := os.join_path(os.vtmp_dir(), 'autofree_elem_result_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_array_element_result_source) or { panic(err) }
	expected := "eeeee\n['eeeee']\nfffff\n['fffff']"
	base := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree', '-gc',
		'none']
	mut args := base.clone()
	args << ['run', source]
	out := os.exec(args)
	assert out.exit_code == 0, out.output
	assert out.output.trim_space().replace('\r\n', '\n') == expected, out.output
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		mut asan_args := base.clone()
		asan_args << ['-cc', 'clang', '-cflags', '-fsanitize=address -g', 'run', source]
		asan := os.exec(asan_args)
		assert asan.exit_code == 0, asan.output
		assert asan.output.contains(expected), asan.output
	}
}
