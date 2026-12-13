module eval

import os

fn check_runtime_typed_output(source string, expected string, stderr bool) {
	dir := os.join_path(os.vtmp_dir(), 'eval_runtime_output_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'output.v')
	os.write_file(path, source) or { panic(err) }
	compiled := os.exec([@VEXE, '-no-parallel', '-cc', @CCOMPILER, '-gc', 'none', 'run', path])
	assert compiled.exit_code == 0, compiled.output
	assert compiled.output == expected
	mut e := create()
	e.run_text(source) or { panic(err) }
	assert e.stdout() == if stderr { '' } else { expected }
	assert e.stderr() == if stderr { expected } else { '' }
}

fn test_eval_output_uses_declared_scalar_types_and_evaluates_once() {
	check_runtime_typed_output(r'
fn next_letter(calls &int) rune {
	unsafe { *calls += 1 }
	return `é`
}

fn main() {
	letter := `é`
	large := u64(0xffffffffffffffff)
	small := u8(255)
	println(letter)
	println(large)
	println(small + 1)
	mut calls := 0
	print("rune=")
	println(next_letter(&calls))
	assert calls == 1
	text := "${next_letter(&calls)}:${large}:${small + 1}"
	assert calls == 2
	println(text)
}
', 'é\n18446744073709551615\n0\nrune=é\né:18446744073709551615:0\n', false)
}

fn test_eval_stderr_uses_declared_scalar_types() {
	check_runtime_typed_output(r'
fn main() {
	letter := `é`
	large := u64(0xffffffffffffffff)
	eprint(letter)
	eprintln(large)
}
', 'é18446744073709551615\n', true)
}
