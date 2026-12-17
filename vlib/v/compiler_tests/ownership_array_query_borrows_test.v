import os

fn test_ownership_array_queries_borrow_inputs() {
	root := os.join_path(os.vtmp_dir(), 'ownership_array_queries_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() {
	item := "one".to_owned()
	values := ["one".to_owned(), "two".to_owned()]
	assert values.contains(item)
	assert item == "one"
	assert values.index(item) == 0
	assert item == "one"
	assert values.last_index(item) == 0
	assert item == "one"
	separator := ", ".to_owned()
	joined := values.join(separator)
	assert joined == "one, two"
	assert separator == ", "
	assert values.len == 2
	assert values.join(separator) == joined
}
')!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-gc', 'none', '-ownership', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
	}
	os.write_file(source, 'struct Search {}

fn (s Search) contains(item string) bool {
	return item.len > 0
}

fn main() {
	item := "one".to_owned()
	_ = Search{}.contains(item)
	println(item)
}
')!
	rejected := os.exec([@VEXE, '-gc', 'none', '-ownership', '-check', source])
	assert rejected.exit_code != 0
	assert rejected.output.contains('use of moved value: `item`'), rejected.output
}
