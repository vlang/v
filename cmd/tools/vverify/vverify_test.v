module main

import os
import rand

fn verify_command(args []string) os.Result {
	// Skip production optimization for the CLI fixture, as in project_verify.
	mut command := [os.getenv_opt('VEXE') or { @VEXE }, '-no-prod-options', 'verify']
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
	assert help.output.contains('--jobs')
	for args in [
		[]string{},
		['--unknown-option'],
		['--solver-kind', 'sundance', 'missing.v'],
		['--solver-kind', 'invalid', 'missing.v'],
		['--timeout-ms', '0', 'missing.v'],
		['--timeout-ms', '3600001', 'missing.v'],
		['--timeout-ms', 'invalid', 'missing.v'],
		['--jobs', '-1', 'missing.v'],
		['--jobs', '1025', 'missing.v'],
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
	loop_path := os.join_path(directory, 'loop.v')
	invalid_path := os.join_path(directory, 'invalid.v')
	identity_path := os.join_path(directory, 'identity.v')
	os.write_file(loop_path, 'fn check(x int) { again: assert x > 0\nunsafe { goto again } }')!
	// This belongs to the modeled scalar syntax, but violates V's main signature.
	// It must fail the full compiler check before a solver can claim a proof.
	os.write_file(invalid_path, 'fn main(x int) { assert x == x }')!
	os.write_file(identity_path, 'fn check(x int) int { return x }')!
	args := ['--solver', 'no-such-verification-solver']
	loop_worker := spawn verify_command([...args, loop_path])
	invalid_worker := spawn verify_command([...args, invalid_path])
	empty := verify_command([...args, identity_path])
	unsupported := loop_worker.wait()
	invalid := invalid_worker.wait()
	assert unsupported.exit_code == 3, unsupported.output
	assert unsupported.output.contains('unsupported'), unsupported.output
	assert !unsupported.output.contains('cannot find Z3'), unsupported.output
	assert invalid.exit_code == 2, invalid.output
	assert invalid.output.contains('type checking failed'), invalid.output
	assert !invalid.output.contains('cannot find Z3'), invalid.output
	// A safe identity has no arithmetic or functional properties to send to a solver.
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
	counterexample := os.join_path(directory, 'increasing with spaces.v')
	os.write_file(counterexample, 'module properties
pub fn increasing(x int) { assert x + 1 > x }
')!
	isolated_worker := spawn verify_command(['--solver', solver, path])
	missing_worker := spawn verify_command(['--solver', os.join_path(directory, 'missing-solver'),
		counterexample])
	failure := verify_command(['--solver', solver, counterexample])
	isolated := isolated_worker.wait()
	missing := missing_worker.wait()
	assert isolated.exit_code == 0, isolated.output
	assert failure.exit_code == 1, failure.output
	assert failure.output.contains('can fail'), failure.output
	assert failure.output.contains('in `increasing`'), failure.output
	assert failure.output.contains('counterexample:'), failure.output
	assert failure.output.contains('x = '), failure.output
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

fn test_cli_failed_callee_without_contract_does_not_block_callers() {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	directory := verify_fixture_directory()
	defer {
		os.rmdir_all(directory) or {}
	}
	path := os.join_path(directory, 'plain.v')
	os.write_file(path, 'module plain
struct Box { x int }
fn (b Box) ratio(y int) int { return b.x / y }
fn unknown(x int) int { return 7 / x }
pub fn safe() { b := Box{ x: 6 } assert b.ratio(2) == 3 }
pub fn unsafe_use() { b := Box{ x: 6 } assert b.ratio(0) == 0 }
pub fn vague() { assert unknown(7) == 1 }
')!
	result := verify_command(['--solver', solver, path])
	// The run fails on the goals of the callees.
	assert result.exit_code == 1, result.output
	assert result.output.contains('can fail in `Box.ratio`'), result.output
	assert result.output.contains('can fail in `unknown`'), result.output
	assert !result.output.contains('depends on unproved contracts'), result.output
	// The goals of an expanded body are checked again for the arguments of each call.
	assert !result.output.contains('can fail in `safe`'), result.output
	assert result.output.contains('can fail in `unsafe_use`'), result.output
	// Any other call gives an unknown value.
	assert result.output.contains('can fail in `vague`'), result.output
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

fn contract_cli_directory() string {
	directory := os.join_path(os.vtmp_dir(), 'vverify_contracts_${rand.uuid_v4()}')
	os.mkdir_all(directory) or { panic(err) }
	return directory
}

fn contract_cli(solver_kind string, solver string, source string) os.Result {
	return verify_command(['--solver-kind', solver_kind, '--solver', solver, source])
}

fn test_contracts_prove_modular_maximum_with_both_solvers() {
	directory := contract_cli_directory()
	defer { os.rmdir_all(directory) or {} }
	path := os.join_path(directory, 'maximum.v')
	os.write_file(path, 'module properties
pub fn maximum(a u32, b u32) u32
	ensures
		result >= a
		result >= b
		result == a || result == b
{
	return if a >= b { a } else { b }
}
pub fn client(a u32, b u32) bool
	ensures result
{
	return maximum(a, b) >= a
}
')!
	for kind in ['z3', 'cvc5'] {
		env_name := if kind == 'z3' { 'Z3_EXE' } else { 'CVC5_EXE' }
		solver := os.find_abs_path_of_executable(os.getenv_opt(env_name) or { kind }) or {
			eprintln('SKIP ${kind} contract integration: install ${kind} or set ${env_name}')
			continue
		}
		result := contract_cli(kind, solver, path)
		assert result.exit_code == 0, '${kind}: ${result.output}'
		assert result.output.contains('0 disproved, 0 unknown'), result.output
		assert result.output.contains('`maximum`'), result.output
		assert result.output.contains('`client`'), result.output
	}
}

fn test_contract_cli_checks_calls_and_blocks_false_callee_guarantees() {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or {
		eprintln('SKIP contract failure integration: install z3 or set Z3_EXE')
		return
	}
	directory := contract_cli_directory()
	defer { os.rmdir_all(directory) or {} }
	precondition_path := os.join_path(directory, 'precondition.v')
	os.write_file(precondition_path, 'module properties
pub fn positive(x int) int
	requires x > 0
	ensures result == x
{
	return x
}
pub fn client(x int) int {
	return positive(x)
}
')!
	false_callee_path := os.join_path(directory, 'false_callee.v')
	os.write_file(false_callee_path, 'module properties
pub fn incorrect(x u32) u32
	ensures result > x
{
	return x
}
pub fn client(x u32) u32
	ensures result > x
{
	return incorrect(x)
}
')!
	precondition_worker := spawn contract_cli('z3', solver, precondition_path)
	false_callee := contract_cli('z3', solver, false_callee_path)
	precondition := precondition_worker.wait()
	assert precondition.exit_code == 1, precondition.output
	assert precondition.output.contains('requires'), precondition.output
	assert precondition.output.contains('counterexample:'), precondition.output
	assert precondition.output.contains('x = '), precondition.output
	assert false_callee.exit_code == 1, false_callee.output
	assert false_callee.output.contains('depends on unproved contracts in `incorrect`'), false_callee.output
	assert false_callee.output.contains('not proved in `client`'), false_callee.output
}

fn test_contract_cli_checks_unannotated_arithmetic_and_unsigned_models() {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or {
		eprintln('SKIP contract arithmetic integration: install z3 or set Z3_EXE')
		return
	}
	directory := contract_cli_directory()
	defer { os.rmdir_all(directory) or {} }
	division_path := os.join_path(directory, 'division.v')
	os.write_file(division_path, 'module properties
pub fn quotient(x u32, y u32) u32 {
	return x / y
}
')!
	boundary_path := os.join_path(directory, 'boundary.v')
	os.write_file(boundary_path, 'module properties
pub fn boundary(x u32) u32
	requires x == ~u32(0)
	ensures result < x
{
	return x
}
')!
	guarded_path := os.join_path(directory, 'guarded.v')
	os.write_file(guarded_path, 'module properties
pub fn guarded(x u32, y u32) bool {
	return y == 0 || x / y <= x
}
')!
	division_worker := spawn contract_cli('z3', solver, division_path)
	boundary_worker := spawn contract_cli('z3', solver, boundary_path)
	guarded := contract_cli('z3', solver, guarded_path)
	division := division_worker.wait()
	boundary := boundary_worker.wait()
	assert division.exit_code == 1, division.output
	assert division.output.contains('y = 0'), division.output
	assert boundary.exit_code == 1, boundary.output
	assert boundary.output.contains('x = 4294967295'), boundary.output
	assert guarded.exit_code == 0, guarded.output
}
