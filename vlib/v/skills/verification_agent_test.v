module main

import json2
import os
import rand

fn test_verify_agent_selection_and_checked_build() ! {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	dir := os.join_path(os.vtmp_dir(), 'verify_agent_' + rand.uuid_v4())
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	output := os.join_path(dir, 'result.exe')
	verify := [@VEXE, '-no-prod-options', 'verify', '--solver', solver, '--agent']
	os.write_file(source, "module main
@[never_panics]
fn broken(x int) {
	if x == 1 { panic('one') }
}
fn reference(x u32) u32 { return x & 3 }
fn optimized(y u32) u32 { return 3 & y }
fn main() {}")!
	bad := os.exec([...verify, '--only', 'broken', source])
	assert bad.exit_code == 1, bad.output
	report := json2.decode[map[string]json2.Any](bad.output)!
	assert report['only']!.str() == 'broken'
	assert report['functions_checked']!.int() == 1
	goal := report['goals']!.as_array()[0].as_map()
	assert goal['counterexample']!.as_array()[0].as_map()['value']!.str() == '1'
	assert goal['obligation']!.as_map()['path_condition']!.str() != ''
	smtlib := goal['obligation']!.as_map()['smtlib']!.str()
	assert smtlib.starts_with('(set-logic ') && smtlib.contains('(check-sat)'), smtlib
	good := os.exec([...verify, '--only', 'optimized', '--equivalent', 'reference', source])
	assert good.exit_code == 0, good.output
	assert good.output.contains('"result":"proved"')
	missing := os.exec([...verify, '--only', 'missing', source])
	assert missing.exit_code == 2, missing.output
	baseline := os.join_path(dir, 'previous.json')
	os.write_file(baseline, bad.output)!
	failed := os.exec([...verify, '--baseline', baseline, '--build', output, source])
	assert failed.exit_code == 1, failed.output
	changes := json2.decode[map[string]json2.Any](failed.output)!
	changed := changes['changed_queries']!.as_array().map(it.str())
	assert 'broken' !in changed
	assert 'reference' in changed
	assert !os.exists(output)
	os.write_file(source, "module main
@[total]
fn down(n int)
	requires n >= 0
{
	mut i := n
	for i > 0 {
		assert i >= 0, 'decreases'
		i--
	}
}
fn main() { down(3) }")!
	built := os.exec([...verify, '--build', output, source])
	assert built.exit_code == 0, built.output
	assert os.is_file(output)
	again := os.exec([...verify, '--build', output, source])
	assert again.exit_code == 2, again.output
}

fn test_bitwise_certificate_replay_needs_no_solver_and_rejects_tampering() ! {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	dir := os.join_path(os.vtmp_dir(), 'verify_certificate_' + rand.uuid_v4())
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'masks.v')
	certificate := os.join_path(dir, 'mask.proof')
	code := 'module main
fn reference(x u32) u32 { return x & 3 }
fn optimized(y u32) u32 { return 3 & y }'
	os.write_file(source, code)!
	args := [@VEXE, '-no-prod-options', 'verify', '--agent', '--only', 'optimized', '--equivalent',
		'reference']
	create := [...args, '--solver', solver, '--emit-certificate', certificate, source]
	written := os.exec(create)
	assert written.exit_code == 0, written.output
	assert os.exec(create).exit_code == 2
	original := os.read_file(certificate)!
	check := [...args, '--solver', os.join_path(dir, 'missing'), '--check-certificate', certificate,
		source]
	replayed := os.exec(check)
	assert replayed.exit_code == 0, replayed.output
	assert replayed.output.contains('"certificate_checked":true')
	assert original.ends_with('1 3\n')
	os.write_file(certificate, original.replace('1 3\n', '1 2\n'))!
	assert os.exec(check).exit_code == 2
	os.write_file(certificate, original)!
	os.write_file(source, code + '\n')!
	assert os.exec(check).exit_code == 2
	os.write_file(source, code.replace('3 & y', '2 & y'))!
	assert os.exec(check).exit_code == 2
}

fn test_agent_incremental_replay_and_effects() ! {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	dir := os.join_path(os.vtmp_dir(), 'verify_followups_' + rand.uuid_v4())
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'checks.v')
	regression := os.join_path(dir, 'cases_test.v')
	cache := os.join_path(dir, 'cache')
	cert := os.join_path(dir, 'proof')
	verify := [@VEXE, '-no-prod-options', 'verify', '--agent', '--jobs', '1']
	args := [...verify, '--solver', solver]
	code := 'module main
fn positive(x u8) requires x > 0 { assert x != 0 }
fn check(x int) { assert x != 1 }'
	os.write_file(source, code)!
	run := os.exec([...args, '--incremental', cache, '--emit-tests', regression, source])
	assert run.exit_code == 1, run.output
	assert os.read_file(regression)!.contains('check(int(1))')
	assert os.exec([@VEXE, '-silent', regression]).exit_code != 0
	assert os.exec([...args, '--emit-tests', regression, source]).exit_code == 2
	os.write_file(source, code.replace('x != 1', 'x == x'))!
	fixed := os.exec([@VEXE, '-silent', regression])
	assert fixed.exit_code == 0, fixed.output
	next := os.exec([...args, '--incremental', cache, source])
	assert next.exit_code == 0, next.output
	report := json2.decode[map[string]json2.Any](next.output)!
	assert report['cached']!.int() == 2, next.output
	assert report['reused_functions']!.as_array().map(it.str()) == ['positive']
	assert report['rechecked_functions']!.as_array().map(it.str()) == ['check']
	policies := ['--require', 'no_alloc,no_write,no_io', '--only', 'positive']
	written := os.exec([...args, ...policies, '--emit-certificate', cert, source])
	assert written.exit_code == 0, written.output
	replay := [...verify, '--solver', os.join_path(dir, 'missing'), ...policies, '--check-certificate',
		cert, source]
	checked := os.exec(replay)
	assert checked.exit_code == 0 && checked.output.contains('"proved":2'), checked.output
	os.write_file(cert, os.read_file(cert)!.replace('unsat', 'sat'))!
	assert os.exec(replay).exit_code == 2
	os.write_file(source, "module main
fn hole(x int) {
	\$if v_proof ? {
		assert x == x, 'hole: check'
	}
}")!
	open := os.exec([...args, source])
	assert open.exit_code == 1 && open.output.contains('"suggestion":"assert x == x"'), open.output
	os.write_file(source, 'module main
fn echo(x int) int { return x }
fn run(x int) int { t := spawn echo(x); return t.wait() }')!
	joined := os.exec([...args, '--require', 'isolated', source])
	assert joined.exit_code == 0, joined.output
	os.write_file(source, 'module main
fn mix(x u32, y u32) u32 { return (x & y) + (x ^ y) }')!
	backend := os.exec([...args, '--check-c-backend', source])
	assert backend.exit_code == 0, backend.output
}

fn test_verify_edits_and_version_comparison() ! {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	dir := os.join_path(os.vtmp_dir(), 'verify_edits_' + rand.uuid_v4())
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'current.v')
	previous := os.join_path(dir, 'old.v')
	copy := os.join_path(dir, 'fixed.v')
	verify := [@VEXE, '-no-prod-options', 'verify', '--agent', '--jobs', '1', '--solver', solver]
	code := "module main
fn count(n int)
	requires n >= 0
{
	\$if v_proof ? {
		assert n >= 0, 'hole: nonnegative'
	}
	mut i := 0
	for i < n {
		i++
	}
	assert i == n
}"
	os.write_file(source, code)!
	repair := [...verify, '--repair', copy, source]
	fixed := os.exec(repair)
	assert fixed.exit_code == 1 && fixed.output.contains('"edits_verified":true'), fixed.output
	assert os.read_file(source)! == code
	text := os.read_file(copy)!
	assert !text.contains('hole:') && text.contains("assert i <= n, 'invariant'"), text
	assert os.exec(repair).exit_code == 2
	assert os.exec([...verify, copy]).exit_code == 0
	os.rm(copy)!
	os.write_file(source, code.replace('assert i == n', 'assert i != n'))!
	bad := os.exec(repair)
	assert bad.exit_code == 1 && !os.exists(copy), bad.output
	os.write_file(source, 'module main\nfn successor(x int) int { return x + 1 }')!
	proposal := os.exec([...verify, '--infer-contracts', '--only', 'successor', source])
	assert proposal.exit_code == 1, proposal.output
	assert proposal.output.contains('"edits_verified":true'), proposal.output
	assert proposal.output.contains('requires x < ') && proposal.output.contains('ensures result == (x + 1)')
	assert !os.read_file(source)!.contains('requires')
	os.write_file(previous, 'module main\nfn pick(a int, b int) int { if a > b { return a }; return b }')!
	compare := [...verify, '--only', 'pick', '--against', previous, source]
	os.write_file(source, 'module main\nfn pick(x int, y int) int { if x < y { return y }; return x }')!
	same := os.exec(compare)
	assert same.exit_code == 0, same.output
	os.write_file(source, 'module main\nfn pick(x int, y int) int { return x }')!
	changed := os.exec(compare)
	assert changed.exit_code == 1 && changed.output.contains('same return value'), changed.output
	assert changed.output.contains('"counterexample":[{'), changed.output
	os.write_file(previous, 'module main\nfn pick(x int) int requires x >= 0 ensures result == x { return x }')!
	os.write_file(source, 'module main\nfn pick(y int) int { return y }')!
	compat := [...verify, '--only', 'pick', '--against', previous, '--preserve-contracts', source]
	weaker := os.exec(compat)
	assert weaker.exit_code == 1 && weaker.output.contains('preserves postconditions'), weaker.output
	os.write_file(source, 'module main\nfn pick(y int) int ensures result == y { return y }')!
	compatible := os.exec(compat)
	assert compatible.exit_code == 0, compatible.output
}

fn test_verify_edits_check_vlib_candidates_without_changing_the_input() ! {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	source := os.join_path(@VMODROOT, 'vlib', 'v', 'skills', 'testdata', 'verifyedits', 'sample.v')
	original := os.read_file(source)!
	dir := os.join_path(os.vtmp_dir(), 'verify_vlib_' + rand.uuid_v4())
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	output := os.join_path(dir, 'fixed.v')
	args := [@VEXE, '-no-prod-options', 'verify', '--agent', '--solver', solver]
	proposal := os.exec([...args, '--only', 'identity', '--infer-contracts', source])
	assert proposal.output.contains('"edits_verified":true'), proposal.output
	assert os.read_file(source)! == original
	repair := os.exec([...args, '--repair', output, source])
	assert repair.exit_code == 1 && repair.output.contains('"edits_verified":true'), repair.output
	assert !os.read_file(output)!.contains('hole: identity')
	assert os.read_file(source)! == original
}
