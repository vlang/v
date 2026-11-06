module fastc

import os
import v.cmdexec

fn test_fastc_comptime_new_allocates_a_default_initialised_pointer() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_new_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main

struct Foo {
	a int = 7
	b string = "hi"
}

fn mk[T]() &T {
	return $new(T)
}

fn read_a(p &Foo) int {
	value := *p
	return value.a
}

fn main() {
	y := mk[Foo]()
	assert read_a(y) == 7
	z := *y
	assert z.a == 7
	assert z.b == "hi"
	w := mk[Foo]()
	assert w != y
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
}
