// vtest ownership
import os

const returned_array_functions = r'
fn eat(a []u8) int {
	return a.len
}

fn make_buf() []u8 {
	mut out := []u8{len: 4}
	for i in 0 .. 4 {
		out[i] = u8(i)
	}
	return out
}
'

fn test_ownership_array_return_is_owned_before_body_check() {
	root := os.join_path(os.vtmp_dir(), 'ownership_array_return_order_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	invalid := r'
fn main() {
	x := make_buf()
	n := eat(x)
	println(x.len + n)
}
'
	valid := r'
fn make_fixed() [2]int {
	fixed := [1, 2]!
	return fixed
}

fn main() {
	x := make_buf()
	n := eat(x.clone())
	assert x.len + n == 8
	assert eat(x) == 4
	a := make_fixed()
	b := a
	assert a[0] + b[0] == 2
}
'
	for flags in [['-ownership'], ['-ownership', '-no-parallel']] {
		for program in [invalid + returned_array_functions, returned_array_functions + invalid] {
			os.write_file(source, program)!
			result := os.exec([@VEXE, ...flags, '-check', source])
			assert result.exit_code != 0, '${flags}: ${result.output}'
			assert result.output.contains('use of moved value: `x`'), '${flags}: ${result.output}'
		}
		os.write_file(source, valid + returned_array_functions)!
		result := os.exec([@VEXE, ...flags, 'run', source])
		assert result.exit_code == 0, '${flags}: ${result.output}'
	}
}
