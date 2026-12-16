module eval

import os

fn test_eval_methods_retain_enum_and_sum_identity_after_expression_blocks() {
	source := '
enum Operation { add multiply }
enum Priority { low high }

fn (operation Operation) binding(fallback Priority) Priority {
	return if operation == .add { .low } else { fallback }
}

struct Left { value int }
struct Right { value int }
type Choice = Left | Right

fn (value Left) label() string { return "payload" }

fn (value Choice) label() string {
	return match value {
		Left { "sum-left" }
		Right { "sum-right" }
	}
}

fn (value Choice) priority(fallback Priority) Priority {
	return match value {
		Left { fallback }
		Right { .low }
	}
}

fn main() {
	assert unsafe { Operation(0) }.binding(.high) == .low
	assert unsafe { Operation(1) }.binding(.high) == .high
	left := Choice(Left{value: 3})
	right := Choice(Right{value: 4})
	assert unsafe { left }.label() == "sum-left"
	assert unsafe { right }.label() == "sum-right"
	assert unsafe { left }.priority(.high) == .high
	assert unsafe { right }.priority(.high) == .low
	println("nominal methods")
}
'
	dir := os.join_path(os.vtmp_dir(), 'eval_nominal_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'nominal.v')
	os.write_file(path, source) or { panic(err) }
	compiled := os.exec([@VEXE, '-no-parallel', '-cc', @CCOMPILER, '-gc', 'none', 'run', path])
	assert compiled.exit_code == 0, compiled.output
	assert compiled.output == 'nominal methods\n'
	mut e := create()
	e.run_text(source) or { panic(err) }
	assert e.stdout() == compiled.output
}
