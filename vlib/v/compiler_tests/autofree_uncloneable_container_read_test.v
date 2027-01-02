import os

// Under -autofree, a read that moves an element out of a container clears the slot.
// A type with no clone() and a free() that does more than free its own fields can't be
// copied instead, so such a read is a compile error that asks for clone().
const row_types = 'struct Row {
	id []u8
}

fn release(id []u8) {
	println(id.len)
}

fn (mut r Row) free() {
	release(r.id)
}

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

const row_map_read = '
fn main() {
	mut m := map[string]Row{}
	m["x"] = Row{
		id: [u8(1)]
	}
	a := m["x"] or { return }
	println(a.id)
}
'

fn autofree_compile(name string, source string) os.Result {
	root := os.join_path(os.vtmp_dir(), 'autofree_uncloneable_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, '${name}.v')
	os.write_file(path, source) or { panic(err) }
	return autofree_check(path)
}

fn autofree_check(path string) os.Result {
	return os.exec([@VEXE, '-autofree', '-gc', 'none', '-check', path])
}

fn test_map_read_of_a_free_type_without_clone() {
	res := autofree_compile('map_read', row_types + row_map_read)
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

const valid_reads = {
	'cloned': cloned_row_types + row_map_read
	'plain':  plain_row_types + row_map_read
	'array':  row_types + '
fn main() {
	rows := [Row{[u8(5)]}]
	println(rows[0].id)
}
'
	'handle': 'struct Handle {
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
'
}

struct ValidReadCheck {
mut:
	result ?os.Result
}

const valid_read_check = &ValidReadCheck{}

// Keep each Row and its methods in a separate module. Check the project on first use
// so running only a rejection test does not compile the valid cases.
fn (mut check ValidReadCheck) run() os.Result {
	if result := check.result {
		return result
	}
	root := os.join_path(os.vtmp_dir(), 'autofree_valid_reads_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	mut imports := []string{}
	mut calls := []string{}
	for name, source in valid_reads {
		mod := 'read_${name}'
		dir := os.join_path(root, mod)
		os.mkdir_all(dir) or { panic(err) }
		fixture := 'module ${mod}\n\n' + source.replace_once('fn main()', 'pub fn exercise()')
		os.write_file(os.join_path(dir, '${mod}.v'), fixture) or { panic(err) }
		imports << 'import ${mod}'
		calls << '\t${mod}.exercise()'
	}
	main := os.join_path(root, 'main.v')
	os.write_file(main, 'module main\n\n${imports.join('\n')}\n\nfn main() {\n${calls.join('\n')}\n}\n') or { panic(err) }
	result := autofree_check(main)
	check.result = result
	return result
}

fn check_valid_read(name string) {
	source := valid_reads[name] or { panic('unknown read case: ${name}') }
	mut check := valid_read_check
	mut res := check.run()
	// A failure in another module may have stopped checking this one.
	if res.exit_code != 0 && !res.output.contains('read_${name}.v:')
		&& valid_reads.keys().any(res.output.contains('read_${it}.v:')) {
		res = autofree_compile(name, source)
	}
	assert res.exit_code == 0, res.output
}

fn test_free_type_with_clone_compiles() {
	check_valid_read('cloned')
}

fn test_type_without_free_compiles() {
	check_valid_read('plain')
}

fn test_local_array_read_compiles() {
	check_valid_read('array')
}

// A type with its own free() and a field that may name a resource keeps moving out of
// its container, so only one of them frees the resource.
fn test_handle_type_without_clone_compiles() {
	check_valid_read('handle')
}
