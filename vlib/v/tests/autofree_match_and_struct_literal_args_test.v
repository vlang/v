import os

// A caller frees a fresh string argument when the callee only reads it through a
// `match`, an `is`, or a struct literal passed to a reader.
const autofree_match_and_struct_literal_args_source = "module main

import os

struct Name {
	text string
}

struct Number {
	n int
}

type Any = Name | Number

fn size(a Any) int {
	return match a {
		Name { a.text.len }
		Number { a.n }
	}
}

fn wrapped(s string) int {
	return size(Name{s})
}

fn kind(s string) int {
	return match s {
		'a' { 1 }
		else { 2 }
	}
}

fn main() {
	mut total := 0
	for _ in 0 .. 3 {
		total += wrapped('x'.repeat(os.args.len))
		total += kind('x'.repeat(os.args.len))
	}
	println(total)
}
"

fn test_autofree_match_and_struct_literal_args() {
	root := os.join_path(os.vtmp_dir(), 'autofree_match_struct_arg_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_match_and_struct_literal_args_source) or { panic(err) }
	base := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree', '-gc',
		'none']
	mut args := base.clone()
	args << ['run', source]
	out := os.exec(args)
	assert out.exit_code == 0, out.output
	assert out.output.trim_space() == '9', out.output
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		mut asan_args := base.clone()
		asan_args << ['-cc', 'clang', '-cflags', '-fsanitize=address -g', 'run', source]
		asan := os.exec(asan_args)
		assert asan.exit_code == 0, asan.output
		assert asan.output.trim_space() == '9', asan.output
	}
}
