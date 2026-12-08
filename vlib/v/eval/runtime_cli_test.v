module eval

import os

fn test_eval_checked_runtime_features_match_compiled_execution() {
	dir := os.join_path(os.vtmp_dir(), 'eval_runtime_cli_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'runtime.v')
	os.write_file(source, '
struct Box[T] {
mut:
	value T
}

fn (box &Box[T]) get() T {
	return box.value
}

enum Mode { off on = 7 }

fn identity[T](value T) T {
	return value
}

fn update(mut box Box[int], pointer &Box[int]) {
	box.value = 12
	assert pointer.value == 12
}

fn main() {
	mut box := Box[u16]{value: 3}
	pointer := &box
	box.value = 9
	println(pointer.get())
	println(identity[Mode](.on))
	narrow := identity[u8](u8(250))
	assert narrow == 250
	println(sizeof(narrow))
	mut count := Box[int]{value: 1}
	update(mut count, &count)
	println(count.value)
}
') or { panic(err) }
	compiled := os.exec([@VEXE, '-gc', 'none', 'run', source])
	assert compiled.exit_code == 0, compiled.output
	interpreted := os.exec([@VEXE, '-gc', 'none', '-b', 'eval', 'run', source])
	assert interpreted.exit_code == 0, interpreted.output
	assert interpreted.output == compiled.output
	assert interpreted.output == '9\non\n1\n12\n'
}
