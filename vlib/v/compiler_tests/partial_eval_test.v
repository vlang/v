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

fn test_partial_eval_prunes_dead_branches() {
	root := os.join_path(os.vtmp_dir(), 'v_partial_eval_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, partial_eval_fixture) or { panic(err) }

	plain_c := os.join_path(root, 'plain.c')
	plain := os.exec([@VEXE, '-o', plain_c, source])
	assert plain.exit_code == 0, plain.output
	plain_text := os.read_file(plain_c) or { panic(err) }
	assert plain_text.contains('dead_branch_marker')

	folded_c := os.join_path(root, 'folded.c')
	folded := os.exec([@VEXE, '-partial-eval', '-o', folded_c, source])
	assert folded.exit_code == 0, folded.output
	folded_text := os.read_file(folded_c) or { panic(err) }
	assert !folded_text.contains('dead_branch_marker')
	assert folded_text.contains('alive')
}

fn test_partial_eval_keeps_program_behaviour() {
	root := os.join_path(os.vtmp_dir(), 'v_partial_eval_run_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, partial_eval_fixture) or { panic(err) }
	exe := os.join_path(root, 'main.exe')
	build := os.exec([@VEXE, '-partial-eval', '-o', exe, source])
	assert build.exit_code == 0, build.output
	run := os.exec([exe])
	assert run.exit_code == 0
	assert run.output.trim_space() == 'alive'
}
