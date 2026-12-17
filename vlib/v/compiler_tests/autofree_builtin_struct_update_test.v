import os

// Under -autofree a struct update copies a variable that is still used, but builtin's
// own `array{...a}` in `grown()` must keep sharing the buffer: a copy there would clone
// the whole array on every push that grows it, and leak the clone.
const builtin_struct_update_source = 'fn main() {
	mut a := []string{}
	for i in 0 .. 100 {
		a << i.str()
	}
	println(a.len)
}
'

fn test_array_grown_does_not_clone_the_array() {
	dir := os.join_path(os.vtmp_dir(), 'autofree_builtin_struct_update_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, builtin_struct_update_source)!
	out := os.join_path(dir, 'main.c')
	res := os.exec([@VEXE, '-autofree', '-gc', 'none', '-o', out, source])
	assert res.exit_code == 0, res.output
	code := os.read_file(out)!
	lines := code.split_into_lines()
	mut body := []string{}
	for i, line in lines {
		if line.contains(' array__grown(array a, ') && line.ends_with(') {') {
			for j in i + 1 .. lines.len {
				if lines[j] == '}' {
					break
				}
				body << lines[j]
			}
			break
		}
	}
	assert body.len > 0, 'array__grown not found'
	assert !body.join('\n').contains('array__clone'), body.join('\n')
}
