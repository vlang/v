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

const targeted_fixture = "module main

const limit = 10

fn classify(n int) string {
	if n > limit {
		return 'dead_big_marker'
	}
	return 'small'
}

fn main() {
	println(classify(5))
}
"

fn test_partial_eval_with_a_target_and_constant_argument() {
	root := os.join_path(os.vtmp_dir(), 'v_partial_eval_target_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, targeted_fixture) or { panic(err) }

	plain_c := os.join_path(root, 'plain.c')
	plain := os.exec([@VEXE, '-partial-eval', '-o', plain_c, source])
	assert plain.exit_code == 0, plain.output
	assert os.read_file(plain_c) or { panic(err) }.contains('dead_big_marker')

	folded_c := os.join_path(root, 'folded.c')
	folded := os.exec([@VEXE, '-partial-eval', '-partial-eval-target=main.classify',
		'-partial-eval-arg=n=5', '-o', folded_c, source])
	assert folded.exit_code == 0, folded.output
	folded_text := os.read_file(folded_c) or { panic(err) }
	assert !folded_text.contains('dead_big_marker')
	assert folded_text.contains('small')

	exe := os.join_path(root, 'main.exe')
	build := os.exec([@VEXE, '-partial-eval', '-partial-eval-target=main.classify',
		'-partial-eval-arg=n=5', '-o', exe, source])
	assert build.exit_code == 0, build.output
	run := os.exec([exe])
	assert run.output.trim_space() == 'small'
}

const struct_target_fixture = "module main

struct Config {
	route string
	limit int
}

const cfg = Config{
	route: '/health'
	limit: 1024
}

fn handle(req string) string {
	if req != cfg.route {
		return 'miss'
	}
	if cfg.limit > 2000 {
		return 'dead_struct_marker'
	}
	return 'ok'
}

fn main() {
	println(handle('/health'))
}
"

fn test_partial_eval_folds_struct_const_selectors() {
	root := os.join_path(os.vtmp_dir(), 'v_partial_eval_struct_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, struct_target_fixture) or { panic(err) }

	plain_c := os.join_path(root, 'plain.c')
	plain := os.exec([@VEXE, '-o', plain_c, source])
	assert plain.exit_code == 0, plain.output
	assert os.read_file(plain_c) or { panic(err) }.contains('dead_struct_marker')

	folded_c := os.join_path(root, 'folded.c')
	folded := os.exec([@VEXE, '-partial-eval', '-o', folded_c, source])
	assert folded.exit_code == 0, folded.output
	folded_text := os.read_file(folded_c) or { panic(err) }
	assert !folded_text.contains('dead_struct_marker')

	exe := os.join_path(root, 'main.exe')
	build := os.exec([@VEXE, '-partial-eval', '-o', exe, source])
	assert build.exit_code == 0, build.output
	run := os.exec([exe])
	assert run.output.trim_space() == 'ok'
}

fn test_partial_eval_rejects_bad_target_requests() {
	root := os.join_path(os.vtmp_dir(), 'v_partial_eval_bad_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, targeted_fixture) or { panic(err) }
	bad_arg := os.exec([@VEXE, '-partial-eval', '-partial-eval-target=main.classify',
		'-partial-eval-arg=n=abc', '-o', os.join_path(root, 'a.c'), source])
	assert bad_arg.exit_code == 2
	missing := os.exec([@VEXE, '-partial-eval', '-partial-eval-target=main.missing', '-o',
		os.join_path(root, 'b.c'), source])
	assert missing.exit_code == 2
}
