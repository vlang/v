import os

const drop_marker_source = r"struct Resource implements Drop {
	id int
}
fn (mut r Resource) drop() {
	println('resource dropped')
}
fn main() {
	{
		r := Resource{id: 7}
		println(r.id)
	}
	println('after')
}
"

fn test_drop_marker_is_destroyed_under_autofree() {
	root := os.join_path(os.vtmp_dir(), 'autofree_drop_marker_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source_file := os.join_path(root, 'main.v')
	os.write_file(source_file, drop_marker_source)!
	for flags in [['-autofree', '-gc', 'none'], ['-ownership', '-autofree', '-gc', 'none']] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', ...flags,
			'run', source_file])
		assert out.exit_code == 0, '${flags}: ${out.output}'
		assert out.output.contains('resource dropped'), '${flags}: ${out.output}'
	}
}
