import os

// An `if` expression passed to `a.delete(...)` hoists a value temp before the
// call, so the receiver must keep its lvalue identity. Snapshotting the array
// header by value would make `delete` shorten only the temp, leaving `a.len`
// unchanged and a stale zero element at the end.
const array_delete_if_arg_source = 'module main

struct Box {
mut:
	items []int
}

fn main() {
	i := 0
	mut a := [1, 2, 3]
	a.delete(if i < 0 { a.len + i } else { i })
	println(a)

	mut b := [1, 2, 3]
	b.delete(i)
	println(b)

	mut box := Box{items: [4, 5, 6]}
	box.items.delete(if i < 0 { box.items.len + i } else { i + 1 })
	println(box.items)
}
'

fn test_array_delete_with_if_expression_arg() {
	root := os.join_path(os.vtmp_dir(), 'array_delete_if_arg_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, array_delete_if_arg_source) or { panic(err) }
	out := os.exec([@VEXE, '-no-retry-compilation', 'run', source])
	assert out.exit_code == 0, out.output
	assert out.output.trim_space().replace('\r\n', '\n') == '[2, 3]\n[2, 3]\n[4, 6]', out.output
}
