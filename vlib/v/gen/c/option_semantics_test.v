module main

import os

fn test_option_rejects_error_state_and_implicit_err() {
	sources := [
		'fn maybe_generic[T]() ?T { return none }
fn check_generic() { _ := maybe_generic[int]() or { println(err); 0 } }',
		'fn maybe_plain() ?int { return none }
fn check_plain() { _ := maybe_plain() or { println(err); 0 } }',
		'fn maybe_guarded() ?int { return none }
fn check_guarded() { if _ := maybe_guarded() {} else { println(err) } }',
		'fn check_return(flag bool) ?int { return if flag { 1 } else { error("failure") } }',
		'fn check_assignment() { mut value := ?string(none)\nvalue = error("failure") }',
	]
	expected := ['`err`', '`err`', '`err`', 'mismatched types', 'cannot assign']
	root := os.join_path(os.vtmp_dir(), 'option_errors_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	for i, source in sources {
		os.write_file(os.join_path(root, 'case_${i}.v'), 'module main\n' + source + '\n')!
	}
	os.write_file(os.join_path(root, 'main.v'), 'fn main() {
	check_generic()
	check_plain()
	check_guarded()
	_ = check_return(true)
	check_assignment()
}
')!
	result := os.exec([@VEXE, '-nocolor', '-check', root])
	assert result.exit_code != 0, result.output
	errors := result.output.split_into_lines().filter(it.contains(': error: '))
	for i, message in expected {
		assert errors.any(it.contains('case_${i}.v:') && it.contains(message)), '${sources[i]}\n${result.output}'
	}
}
