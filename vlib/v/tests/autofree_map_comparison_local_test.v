import os

// Comparing two maps with `==`/`!=` built a synthetic `if` that consumed the
// ownership drops of the enclosing block, so a local declared in the same block
// was freed before its later use and freed again at scope end (#36506).
const autofree_map_comparison_local_source = "fn main() {
	n := 1
	old := {
		'port': 'a\${n}'
	}
	new := {
		'port': 'b\${n}'
	}
	if n == 1 {
		title := 'compare \${n}'
		changed := old != new
		println(title)
		println(changed)
	}
	if n == 1 {
		title := 'done \${n}'
		println(title)
	}
}
"

fn test_autofree_map_comparison_keeps_block_locals() {
	root := os.join_path(os.vtmp_dir(), 'autofree_map_comparison_local_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_map_comparison_local_source) or { panic(err) }
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', 'run', source])
	assert out.exit_code == 0, out.output
	assert out.output == 'compare 1\ntrue\ndone 1\n', out.output
}
