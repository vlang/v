// vtest ownership
import os

// Removing an element whose ownership was moved to a local must be rejected.
const delete_moved_source = 'fn main() {
	n := 1
	mut keys := ["a \${n}", "b \${n}"]
	first := keys[0]
	keys.delete(0)
	println(first)
}
'

fn test_ownership_array_delete_moved_element() {
	dir := os.join_path(os.vtmp_dir(), 'ownership_delete_moved_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, delete_moved_source)!
	bin := os.join_path(dir, 'main.exe')
	res := os.exec([@VEXE, '-ownership', '-o', bin, source])
	assert res.exit_code != 0, res.output
	assert res.output.contains('use of moved value: `keys[0]`'), res.output
}
