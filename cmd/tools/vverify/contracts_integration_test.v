module main

import os
import rand

fn contract_cli_directory() string {
	directory := os.join_path(os.vtmp_dir(), 'vverify_contracts_${rand.uuid_v4()}')
	os.mkdir_all(directory) or { panic(err) }
	return directory
}

fn contract_cli(solver_kind string, solver string, source string) os.Result {
	compiler := os.getenv_opt('VEXE') or { @VEXE }
	return os.exec([compiler, 'verify', '--solver-kind', solver_kind, '--solver', solver, source])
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
	path := os.join_path(directory, 'calls.v')
	os.write_file(path, 'module properties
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
	precondition := contract_cli('z3', solver, path)
	assert precondition.exit_code == 1, precondition.output
	assert precondition.output.contains('requires'), precondition.output
	assert precondition.output.contains('counterexample:'), precondition.output
	assert precondition.output.contains('x = '), precondition.output
	os.write_file(path, 'module properties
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
	false_callee := contract_cli('z3', solver, path)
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
	path := os.join_path(directory, 'arithmetic.v')
	os.write_file(path, 'module properties
pub fn quotient(x u32, y u32) u32 {
	return x / y
}
')!
	division := contract_cli('z3', solver, path)
	assert division.exit_code == 1, division.output
	assert division.output.contains('y = 0'), division.output
	os.write_file(path, 'module properties
pub fn boundary(x u32) u32
	requires x == ~u32(0)
	ensures result < x
{
	return x
}
')!
	boundary := contract_cli('z3', solver, path)
	assert boundary.exit_code == 1, boundary.output
	assert boundary.output.contains('x = 4294967295'), boundary.output
	os.write_file(path, 'module properties
pub fn guarded(x u32, y u32) bool {
	return y == 0 || x / y <= x
}
')!
	guarded := contract_cli('z3', solver, path)
	assert guarded.exit_code == 0, guarded.output
}
