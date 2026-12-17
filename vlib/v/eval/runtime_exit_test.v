module eval

import os

fn test_eval_exit_stops_execution_and_resets_between_runs() {
	mut e := create()
	e.run_text('fn stop() { exit(7) }\nfn main() { println("before"); stop(); println("after") }') or {
		panic(err)
	}
	assert e.stdout() == 'before\n'
	assert e.exit_code() == 7
	e.run_text('fn main() { println("next") }') or { panic(err) }
	assert e.stdout() == 'next\n'
	assert e.exit_code() == 0
	e.run_text('fn main() { exit(0); println("unreachable") }') or { panic(err) }
	assert e.stdout() == ''
	assert e.exit_code() == 0
}

fn test_eval_cli_preserves_program_exit_status() {
	dir := os.join_path(os.vtmp_dir(), 'eval_runtime_exit_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'exit.v')
	os.write_file(source, 'fn main() { println("exit status"); exit(7) }') or { panic(err) }
	result := os.exec([@VEXE, '-gc', 'none', '-b', 'eval', 'run', source])
	assert result.exit_code == 7, result.output
	assert result.output == 'exit status\n'
}

fn test_eval_panic_is_reported_and_resets_between_runs() {
	mut e := create()
	e.run_text('fn f() !int { panic("boom") }\nfn main() { println("before"); x := f() or { 5 }; println(x) }') or {
		assert err.msg() == 'boom'
	}
	assert e.stdout() == 'before\n'
	assert e.panic_message()? == 'boom'
	e.run_text('fn main() { println("next") }') or { panic(err) }
	assert e.panic_message() == none
	e.run_text('fn main() { _ := [1][3] }') or {}
	assert e.panic_message() == none
}

fn test_eval_cli_reports_panics_like_compiled_programs() {
	dir := os.join_path(os.vtmp_dir(), 'eval_runtime_panic_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'panic.v')
	os.write_file(source, 'fn main() { println("before"); panic("boom") }') or { panic(err) }
	result := os.exec([@VEXE, '-gc', 'none', '-b', 'eval', 'run', source])
	assert result.exit_code == 1, result.output
	assert result.output == 'before\nV panic: boom\n'
}
