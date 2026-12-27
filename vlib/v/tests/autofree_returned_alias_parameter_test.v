import os

// These functions have a parameter whose type is an alias of string. With -autofree, a returned
// parameter is a copy, so the caller can free the argument and the result.
const autofree_returned_alias_parameter_source = "module main

type Str = string

fn (s Str) same() Str {
	return s
}

fn echo(s Str) Str {
	return s
}

fn plain(s Str) string {
	return s
}

fn method(i int) string {
	s := 'x\${i}y'
	x := Str(s)
	y := x.same()
	return string(y)
}

fn argument(i int) string {
	s := 'x\${i}y'
	y := echo(s)
	return y
}

fn result(i int) string {
	s := 'x\${i}y'
	y := string(echo(s))
	return y
}

fn string_result(i int) string {
	s := 'x\${i}y'
	y := plain(s)
	return y
}

fn main() {
	for i in 0 .. 3 {
		println(method(i))
		println(argument(i))
		println(result(i))
		println(string_result(i))
	}
}
"

fn test_autofree_copies_a_returned_alias_parameter() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_alias_parameter_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_alias_parameter_source)!
	mut expected := []string{}
	for i in 0 .. 3 {
		for _ in 0 .. 4 {
			expected << 'x${i}y'
		}
	}
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', 'run', source])
	assert out.exit_code == 0, out.output
	assert out.output.trim_space().split_into_lines() == expected, out.output
}
