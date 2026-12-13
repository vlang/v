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
	assert help.output.contains('--solver-kind')
	for args in [
		[]string{},
		['--unknown-option'],
		['--solver-kind', 'sundance', 'missing.v'],
		['--solver-kind', 'invalid', 'missing.v'],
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
	os.write_file(path, 'fn check(x int) { for { assert x > 0 } }')!
	unsupported := verify_command(['--solver', 'no-such-verification-solver', path])
	assert unsupported.exit_code == 3, unsupported.output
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
	// A safe identity has no arithmetic or functional properties to send to a solver.
	empty := verify_command(['--solver', 'no-such-verification-solver', path])
	assert empty.exit_code == 0, empty.output
	assert empty.output.contains('0 proved, 0 disproved, 0 unknown; 1 functions checked'), empty.output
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
	assert replayed.output.replace('\r\n', '\n').trim_space() == 'unsat\nunsat', replayed.output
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
	assert failure.output.contains('can fail'), failure.output
	assert failure.output.contains('in `increasing`'), failure.output
	assert failure.output.contains('counterexample:'), failure.output
	assert failure.output.contains('x = '), failure.output
	missing := verify_command(['--solver', os.join_path(directory, 'missing-solver'), path])
	assert missing.exit_code == 2, missing.output
	assert missing.output.contains('cannot find Z3'), missing.output
}

fn test_cli_cvc5_proof_and_unsigned_counterexample() {
	solver_name := os.getenv_opt('CVC5_EXE') or { 'cvc5' }
	solver := os.find_abs_path_of_executable(solver_name) or {
		eprintln('SKIP cvc5 CLI integration: set CVC5_EXE or install cvc5 on PATH')
		return
	}
	directory := verify_fixture_directory()
	defer {
		os.rmdir_all(directory) or {}
	}
	path := os.join_path(directory, 'unsigned.v')
	queries := os.join_path(directory, 'unsigned.smt2')
	os.write_file(path, 'pub fn reflexive(x u32) { assert x == x }')!
	proof := verify_command(['--solver-kind', 'cvc5', '--solver', solver, '--emit-smt', queries,
		path])
	assert proof.exit_code == 0, proof.output
	assert proof.output.contains('1 proved, 0 disproved, 0 unknown'), proof.output
	replayed := os.exec([solver, '--lang=smt2', queries])
	assert replayed.exit_code == 0, replayed.output
	assert replayed.output.trim_space() == 'unsat', replayed.output
	os.write_file(path, 'pub fn not_maximum(x u32) { assert x < ~u32(0) }')!
	failure := verify_command(['--solver-kind', 'cvc5', '--solver', solver, path])
	assert failure.exit_code == 1, failure.output
	assert failure.output.contains('can fail'), failure.output
	assert failure.output.contains('x < ~u32(0)'), failure.output
	assert failure.output.contains('x = 4294967295 (u32)'), failure.output
	assert failure.output.contains('${path}:1:'), failure.output
}

fn test_cli_unproved_callee_contract_blocks_dependent_proofs() {
	solver := os.getenv_opt('Z3_EXE') or { 'z3' }
	os.find_abs_path_of_executable(solver) or { return }
	directory := verify_fixture_directory()
	defer {
		os.rmdir_all(directory) or {}
	}
	path := os.join_path(directory, 'contracts.v')
	os.write_file(path, 'module contracts
pub fn wrong(x u32) u32
ensures result > x
{
    return x
}
pub fn caller(x u32) u32
ensures result > x
{
    return wrong(x)
}
')!
	result := verify_command(['--solver', solver, path])
	assert result.exit_code == 1, result.output
	assert result.output.contains('can fail in `wrong`'), result.output
	assert result.output.contains('not proved in `caller`'), result.output
	assert result.output.contains('depends on unproved contracts in `wrong`'), result.output
	assert !result.output.contains(': proved '), result.output
}

fn test_cli_arithmetic_diagnostics_name_the_failure_and_input() {
	solver := os.getenv_opt('Z3_EXE') or { 'z3' }
	os.find_abs_path_of_executable(solver) or { return }
	directory := verify_fixture_directory()
	defer {
		os.rmdir_all(directory) or {}
	}
	path := os.join_path(directory, 'division.v')
	os.write_file(path, 'pub fn divide(n u32, d u32) u32 { return n / d }')!
	result := verify_command(['--solver', solver, path])
	assert result.exit_code == 1, result.output
	assert result.output.contains('division'), result.output
	assert result.output.contains('can fail in `divide`'), result.output
	assert result.output.contains('d = 0 (u32)'), result.output
	assert result.output.contains('${path}:1:'), result.output
}

fn test_cli_covers_every_math_bits_function_on_arm64() {
	$if !arm64 {
		return
	}
	bits := os.real_path(os.join_path(@VMODROOT, 'vlib', 'math', 'bits'))
	// Translation and the skip report precede the solver.
	result := verify_command(['--solver', 'no-such-verification-solver', bits])
	assert result.exit_code == 2, result.output
	assert !result.output.contains('skipped `'), result.output
	assert result.output.contains('cannot find Z3'), result.output
}
