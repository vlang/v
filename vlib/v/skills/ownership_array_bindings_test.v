import os

fn test_ownership_array_bindings_shadow_moved_locals() {
	root := os.join_path(os.vtmp_dir(), 'ownership_array_bindings_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	body := 'fn main() {
	n := 1
	a := ["a\${n}"]
	b := ["b\${n}"]
	it := ["it\${n}"]
	rows := [a, b, it]
	mut ports := [3, 1, 2]
	ports.sort(a < b)
	assert ports == [1, 2, 3]
	assert ports.sorted(a > b) == [3, 2, 1]
	assert ports.filter(it > 1) == [2, 3]
	assert rows == [["a1"], ["b1"], ["it1"]]
'
	os.write_file(source, body + '}')!
	out := os.exec([@VEXE, '-ownership', '-o', os.join_path(root, 'out'), 'run', source])
	assert out.exit_code == 0, out.output
	os.write_file(source, body + '
	println(a)
	println(b)
	println(it)
}')!
	rejected := os.exec([@VEXE, '-ownership', '-check', source])
	assert rejected.exit_code != 0
	for name in ['a', 'b', 'it'] {
		assert rejected.output.contains('use of moved value: `${name}`'), rejected.output
	}
}
