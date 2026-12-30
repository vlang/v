import os

// Returning a call that hands back its sole aliased argument as one slot of a
// multi-value result left the local owned in the callee, so its scope-end drop
// freed the storage the caller received (#36508).
const autofree_multi_return_call_source_source = "fn with_count(names []string) ([]string, int) {
	return names, names.len
}

fn load(n int) ([]string, int) {
	names := ['a\${n}', 'b\${n}']
	return with_count(names)
}

fn main() {
	names, count := load(1)
	println(names)
	println(count)
}
"

fn test_autofree_multi_return_call_source() {
	root := os.join_path(os.vtmp_dir(), 'autofree_multi_return_call_source_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_multi_return_call_source_source) or { panic(err) }
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', 'run', source])
	assert out.exit_code == 0, out.output
	assert out.output == "['a1', 'b1']\n2\n", out.output
}
