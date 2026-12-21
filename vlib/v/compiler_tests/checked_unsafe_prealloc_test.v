import os

fn test_checked_unsafe_rejects_explicit_prealloc() {
	root := os.join_path(os.vtmp_dir(), 'checked_prealloc_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() {\n\tprintln(1)\n}\n')!
	output := os.join_path(root, 'main.c')
	res := os.exec([@VEXE, '-checked-unsafe', '-prealloc', '-o', output, source])
	assert res.exit_code != 0, res.output
	assert res.output.contains('`-checked-unsafe` cannot be used with `-prealloc`'), res.output
}
