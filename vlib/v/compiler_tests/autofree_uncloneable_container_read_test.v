import os

// Under -autofree, a read that moves an element out of a container clears the slot.
// A type with its own free() and no clone() can't be copied instead, so such a read
// is a compile error that asks for clone().
const row_types = 'struct Row {
	id []u8
}

fn (mut r Row) free() {}

struct Change {
	before Row
	after  Row
}
'

const cloned_row_types = 'struct Row {
	id []u8
}

fn (mut r Row) free() {}

fn (r Row) clone() Row {
	return Row{
		id: r.id.clone()
	}
}
'

const plain_row_types = 'struct Row {
	id []u8
}
'

fn autofree_compile(name string, source string) os.Result {
	root := os.join_path(os.vtmp_dir(), 'autofree_uncloneable_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, '${name}.v')
	os.write_file(path, source) or { panic(err) }
	return os.exec([@VEXE, '-autofree', '-gc', 'none', '-check', path])
}

fn test_map_read_of_a_free_type_without_clone() {
	res := autofree_compile('map_read', row_types + '
fn main() {
	mut m := map[string]Row{}
	m["x"] = Row{
		id: [u8(1)]
	}
	a := m["x"] or { return }
	println(a.id)
}
')
	assert res.exit_code != 0
	assert res.output.contains('cannot read a `Row` out of `m` with -autofree: `Row` has a `free()` method but no `clone()` method'), res.output
}

fn test_nested_free_type_without_clone() {
	res := autofree_compile('nested', row_types + '
fn first(m map[int]Change) int {
	ch := m[1] or { return 0 }
	return ch.before.id.len
}

fn main() {
	println(first({
		1: Change{Row{[u8(1)]}, Row{[u8(2)]}}
	}))
}
')
	assert res.exit_code != 0
	assert res.output.contains('cannot read a `Change` out of `m` with -autofree: `Row` has a `free()` method but no `clone()` method'), res.output
}

fn test_free_type_with_clone_compiles() {
	res := autofree_compile('cloned', cloned_row_types + '
fn main() {
	mut m := map[string]Row{}
	m["x"] = Row{
		id: [u8(1)]
	}
	a := m["x"] or { return }
	println(a.id)
}
')
	assert res.exit_code == 0, res.output
}

fn test_type_without_free_compiles() {
	res := autofree_compile('plain', plain_row_types + '
fn main() {
	mut m := map[string]Row{}
	m["x"] = Row{
		id: [u8(1)]
	}
	a := m["x"] or { return }
	println(a.id)
}
')
	assert res.exit_code == 0, res.output
}

fn test_local_array_read_compiles() {
	res := autofree_compile('array', row_types + '
fn main() {
	rows := [Row{[u8(5)]}]
	println(rows[0].id)
}
')
	assert res.exit_code == 0, res.output
}

// A type with its own free() and a field that may name a resource keeps moving out of
// its container, so only one of them frees the resource.
fn test_handle_type_without_clone_compiles() {
	res := autofree_compile('handle', 'struct Handle {
	fd   int
	name string
}

fn (mut h Handle) free() {}

fn main() {
	mut m := map[string]Handle{}
	m["x"] = Handle{3, "a"}
	h := m["x"] or { return }
	println(h.fd)
}
')
	assert res.exit_code == 0, res.output
}
