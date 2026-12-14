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
	compiled := os.exec([@VEXE, '-no-parallel', '-cc', @CCOMPILER, '-gc', 'none', 'run', source])
	assert compiled.exit_code == 0, compiled.output
	interpreted := os.exec([@VEXE, '-gc', 'none', '-b', 'eval', 'run', source])
	assert interpreted.exit_code == 0, interpreted.output
	assert interpreted.output == compiled.output
	assert interpreted.output == '9\non\n1\n12\n'
}

fn test_eval_checked_runtime_storage_and_builder_match_compiled_execution() {
	dir := os.join_path(os.vtmp_dir(), 'eval_runtime_storage_cli_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'runtime_storage.v')
	os.write_file(source, '
import strings

@[flag]
enum Feature { memory collections sorting }

fn compare(a &u32, b &u32) int {
	return if *a < *b { -1 } else if *a > *b { 1 } else { 0 }
}

fn main() {
	mut builder := strings.new_builder(2)
	builder.write_string("compiler")
	builder.write_u8(`:`)
	builder.write_string("eval")
	text := builder.str()
	assert text == "compiler:eval"
	assert builder.len == 0
	println(text)
	for byte in "Az" { assert byte.is_letter() }
	for byte in [u8(65), 90] { assert byte.is_letter() }
	unsafe {
		buffer := malloc(3 * int(sizeof(u32)))
		mut words := &u32(buffer)
		words[0] = u32(8)
		words[1] = u32(2)
		words[2] = u32(5)
		copied := malloc(3 * int(sizeof(u32)))
		vmemcpy(copied, buffer, 3 * int(sizeof(u32)))
		mut native := []u32(array{data: copied, len: 3, cap: 3, element_size: int(sizeof(u32))})
		native.sort_with_compare(compare)
		assert native == [u32(2), 5, 8]
		assert words[0] == 8
		println(native)
		free(buffer)
		free(copied)
	}
	mut values := [7, 3, 5]
	mut view := unsafe { values[..] }
	pointer := unsafe { &values[0] }
	values = [100]
	view.sort(a < b)
	assert unsafe { *pointer } == 3
	assert values == [100]
	println(view)
	println(values[0])
	mut entries := {"one": 1}
	old := unsafe { &entries["one"] }
	entries = {"new": 9}
	unsafe { *old = 4 }
	assert entries == {"new": 9}
	println(unsafe { *old })
	moved := entries.move()
	assert entries.len == 0
	println(moved["new"])
	mut features := Feature.memory
	features.set(.collections)
	features.toggle(.sorting)
	assert features.all(.memory | .collections | .sorting)
	features.clear(.memory)
	assert !features.has(.memory)
	println(features.all(.collections | .sorting))
}
') or { panic(err) }
	compiled := os.exec([@VEXE, '-no-parallel', '-cc', @CCOMPILER, '-gc', 'none', 'run', source])
	assert compiled.exit_code == 0, compiled.output
	assert compiled.output == 'compiler:eval\n[2, 5, 8]\n[3, 5, 7]\n100\n4\n9\ntrue\n'
	interpreted := os.exec([@VEXE, '-gc', 'none', '-b', 'eval', 'run', source])
	assert interpreted.exit_code == 0, interpreted.output
	assert interpreted.output == compiled.output
}
