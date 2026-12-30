import os

// An index assignment stored a bare element read without cloning it, so the
// destination element shared the source container's storage; when the source
// container died first, the stored element dangled and was freed twice (#36509).
const autofree_index_assign_clones_source = "struct Row {
	cells []string
}

fn first(names []string) Row {
	mut out := []string{len: 1}
	out[0] = names[0]
	return Row{
		cells: out
	}
}

fn main() {
	n := 1
	names := ['a\${n}', 'b\${n}']
	row := first(names)
	println(row.cells)
	println(names)
}
"

fn test_autofree_index_assign_clones_borrowed_element() {
	root := os.join_path(os.vtmp_dir(), 'autofree_index_assign_clones_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_index_assign_clones_source) or { panic(err) }
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', 'run', source])
	assert out.exit_code == 0, out.output
	assert out.output == "['a1']\n['a1', 'b1']\n", out.output
}
