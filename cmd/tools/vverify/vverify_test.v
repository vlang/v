module main

import os
import rand

fn verify_command(args []string) os.Result {
	mut command := [os.getenv_opt('VEXE') or { @VEXE }, 'verify']
	command << args
	return os.exec(command)
}

fn verify_fixture_directory() string {
	path := os.join_path(os.vtmp_dir(), 'vverify_cli_${rand.uuid_v4()}')
	os.mkdir_all(path) or { panic(err) }
	return path
}

fn test_cli_help_and_argument_errors() {
	help := verify_command(['--help'])
	assert help.exit_code == 0, help.output
	assert help.output.contains('v verify')
	assert help.output.contains('--timeout-ms')
	for args in [
		[]string{},
		['--unknown-option'],
		['--timeout-ms', '0', 'missing.v'],
		['--timeout-ms', '3600001', 'missing.v'],
		['--timeout-ms', 'invalid', 'missing.v'],
		['missing.v'],
	] {
		result := verify_command(args)
		assert result.exit_code == 2, '${args}: ${result.output}'
	}
}

fn test_cli_rejects_unsupported_and_invalid_v_before_running_solver() {
	directory := verify_fixture_directory()
	defer {
		os.rmdir_all(directory) or {}
	}
	path := os.join_path(directory, 'invalid.v')
	os.write_file(path, 'fn check(x int) { for x > 0 { assert x > 0 } }')!
	unsupported := verify_command(['--solver', 'no-such-verification-solver', path])
	assert unsupported.exit_code == 2, unsupported.output
	assert unsupported.output.contains('unsupported'), unsupported.output
	assert !unsupported.output.contains('cannot find Z3'), unsupported.output
	// This belongs to the modeled scalar syntax, but violates V's main signature.
	// It must fail the full compiler check before a solver can claim a proof.
	os.write_file(path, 'fn main(x int) { assert x == x }')!
	invalid := verify_command(['--solver', 'no-such-verification-solver', path])
	assert invalid.exit_code == 2, invalid.output
	assert invalid.output.contains('type checking failed'), invalid.output
	assert !invalid.output.contains('cannot find Z3'), invalid.output
	os.write_file(path, 'fn check(x int) int { return x }')!
	empty := verify_command([path])
	assert empty.exit_code == 2, empty.output
	assert empty.output.contains('no assertions'), empty.output
}

fn test_cli_proof_counterexample_and_replayable_smt() {
	solver_name := os.getenv_opt('Z3_EXE') or { 'z3' }
	solver := os.find_abs_path_of_executable(solver_name) or {
		eprintln('SKIP vverify integration: set Z3_EXE or install z3 on PATH')
		return
	}
	directory := verify_fixture_directory()
	defer {
		os.rmdir_all(directory) or {}
	}
	path := os.join_path(directory, 'properties with spaces.v')
	queries := os.join_path(directory, 'proof.smt2')
	os.write_file(path, 'module properties
pub fn choose(x int, y int) int {
	mut result := x
	if y > x { result = y }
	assert result >= x
	assert result >= y
	return result
}
')!
	proof := verify_command(['--solver', solver, '--emit-smt', queries, path])
	assert proof.exit_code == 0, proof.output
	assert proof.output.contains('2 proved, 0 disproved, 0 unknown; 1 functions checked'), proof.output
	assert os.is_file(queries)
	replayed := os.exec([solver, '-smt2', queries])
	assert replayed.exit_code == 0, replayed.output
	assert replayed.output.trim_space() == 'unsat\nunsat', replayed.output
	original := os.read_file(path)!
	overwrite := verify_command(['--emit-smt', path, path])
	assert overwrite.exit_code == 2, overwrite.output
	assert overwrite.output.contains('refusing to overwrite'), overwrite.output
	assert os.read_file(path)! == original
	// Rechecking a snapshot must not load this malformed sibling file.
	os.write_file(os.join_path(directory, 'broken.v'), 'this is not valid V code @@@')!
	isolated := verify_command(['--solver', solver, path])
	assert isolated.exit_code == 0, isolated.output
	os.write_file(path, 'module properties
pub fn increasing(x int) { assert x + 1 > x }
')!
	failure := verify_command(['--solver', solver, path])
	assert failure.exit_code == 1, failure.output
	assert failure.output.contains('assertion can fail'), failure.output
	assert failure.output.contains('counterexample:'), failure.output
	assert failure.output.contains('x = '), failure.output
	assert failure.output.contains('0 proved, 1 disproved, 0 unknown'), failure.output
	missing := verify_command(['--solver', os.join_path(directory, 'missing-solver'), path])
	assert missing.exit_code == 2, missing.output
	assert missing.output.contains('cannot find Z3'), missing.output
}
