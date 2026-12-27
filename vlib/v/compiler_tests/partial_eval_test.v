import os

const partial_eval_fixture = "module main

const debug = false

fn main() {
	if debug {
		println('dead_branch_marker')
	}
	println('alive')
}
"

const partial_eval_root = os.join_path(os.vtmp_dir(), 'v_partial_eval_${os.getpid()}')
const partial_eval_source = os.join_path(partial_eval_root, 'main.v')
const partial_eval_exe = os.join_path(partial_eval_root, 'main.exe')

fn testsuite_begin() {
	os.mkdir_all(partial_eval_root)!
	os.write_file(partial_eval_source, partial_eval_fixture)!
	// Explicit -b c keeps the generated C alongside the executable for both tests.
	build := os.exec([@VEXE, '-partial-eval', '-b', 'c', '-o', partial_eval_exe, partial_eval_source])
	assert build.exit_code == 0, build.output
}

fn testsuite_end() {
	os.rmdir_all(partial_eval_root) or {}
}

fn test_partial_eval_prunes_dead_branches() {
	plain_c := os.join_path(partial_eval_root, 'plain.c')
	plain := os.exec([@VEXE, '-o', plain_c, partial_eval_source])
	assert plain.exit_code == 0, plain.output
	plain_text := os.read_file(plain_c)!
	assert plain_text.contains('dead_branch_marker')

	folded_text := os.read_file(partial_eval_exe + '.c')!
	assert !folded_text.contains('dead_branch_marker')
	assert folded_text.contains('alive')
}

fn test_partial_eval_keeps_program_behaviour() {
	run := os.exec([partial_eval_exe])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'alive'
}
