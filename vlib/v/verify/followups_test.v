module verify

import os
import rand

fn followup_program(source string, requirements []string) !Program {
	return generate_selected([SourceFile{ file: 'check.v', source: source, module_name: 'main' }],
		32,
		requirements: requirements
		with_context: true
		replay:       true
	)
}

fn test_finite_checks_every_goal_and_rejects_unsupported_queries() ! {
	source := 'fn inc(x u8) u8
		requires x < 255
		ensures result > x
	{ return x + 1 }'
	program := followup_program(source, [])!
	assert program.obligations.len >= 3, program.skipped.str()
	certificate := finite_certificate(source, program.obligations)!
	assert certificate.contains(' sat 0\n')
	assert certificate.count(' unsat 256\n') == program.obligations.len - 1
	for bad in [
		source.replace('x < 255', 'x < 0'),
		source.replace('result > x', 'result == x'),
		'fn fail(x i8) { assert x >= 0 }',
		'fn large(x int) { assert x == x }',
		'fn hole(x bool) { \$if v_proof ? { assert x == x, "hole: check" } }',
	] {
		cases := followup_program(bad, [])!
		assert cases.obligations.len > 0, cases.skipped.str()
		if _ := finite_certificate(bad, cases.obligations) {
			assert false, bad
		}
	}
	branches := 'fn f(x i8, flag bool) { if flag && x < 0 { assert x <= -1 } }'
	signed := followup_program(branches, [])!
	assert finite_certificate(branches, signed.obligations)!.contains('unsat 512')
}

fn test_effect_closure_and_worker_ownership() ! {
	pure := 'fn echo(x int) int { return x }
	fn run(x int) int { return echo(x) }'
	mut checks := followup_program(pure, ['no_io', 'no_write', 'no_alloc'])!
	assert checks.checked_names == ['echo', 'run'], checks.skipped.str()
	static_worker := followup_program('@[unsafe]
fn run() { mut static n := 0; n++ }', ['isolated'])!
	assert static_worker.skipped.any(it.reason.contains('static and shared storage')), static_worker.skipped.str()
	for bad in [
		pure.replace('return x', 'mut y := x; y++; return y'),
		'fn run(x int) { p := &x; assert *p == x }',
		'fn run(x int) { println(x) }',
		'fn run(x []int) int { return x.len }',
	] {
		checks = followup_program(bad, ['no_write', 'no_alloc', 'no_io'])!
		assert checks.requires_coverage
		assert 'run' !in checks.checked_names, bad
	}
	worker := 'fn echo(x int) int { return x }
	fn run(x int) int { t := spawn echo(x); return t.wait() }'
	checks = followup_program(worker, ['isolated'])!
	assert checks.skipped.len == 0, checks.skipped.str()
	assert checks.obligations.any(it.description.contains('joined before return') && it.condition == 'true'), checks.obligations.str()
	for bad in [worker.replace('t :=', '_ :='),
		worker.replace('return t.wait()', 'alias := t; return alias.wait()'),
		worker.replace('t := spawn echo(x); return t.wait()', 'if x > 0 { t := spawn echo(x); return t.wait() }; return 0')] {
		broken := followup_program(bad, ['isolated'])!
		assert broken.skipped.len > 0, bad
	}
	conflict := followup_program(worker, ['isolated', 'no_alloc'])!
	assert conflict.skipped.len > 0
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	for goal in checks.obligations {
		assert check(goal, SolverConfig{ executable: solver })!.status == .proved
	}
	missing := followup_program(worker.replace('return t.wait()', 'if x > 0 { return x }; return t.wait()'), ['isolated'])!
	dropped := missing.obligations.filter(it.description.contains('joined before return'))
	assert dropped.len == 2, missing.skipped.str()
	assert check(dropped[0], SolverConfig{ executable: solver })!.status == .disproved
}

fn test_incremental_feasibility_and_advisory_suggestions() ! {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	dir := os.join_path(os.vtmp_dir(), 'verify_changes_' + rand.uuid_v4())
	defer { os.rmdir_all(dir) or {} }
	config := SolverConfig{ executable: solver, cache_dir: dir, incremental: true, suggest: true }
	mut session := new_solver(config)!
	code := 'fn f(x int) requires x > 0 {
		\$if v_proof ? { assert x >= 0, "hole: sign" }
		assert x > 0
	}'
	program := followup_program(code, [])!
	assert program.obligations.len == 3, program.skipped.str()
	for pass in 0 .. 2 {
		for goal in program.obligations {
			answer := session.check(goal)!
			if goal.open_hole {
				assert !answer.cached && answer.status == .unknown
				assert answer.suggestion == 'assert x >= 0', answer.str()
			} else {
				assert answer.status == .proved
				assert answer.cached == (pass == 1)
			}
		}
	}
	// Only a shared definition changes. The assertion suffix alone is not a cache key.
	reversed := followup_program(code.replace('requires x > 0', 'requires x < 0'), [])!
	assert session.check(reversed.obligations.last())!.status == .disproved
	// The same query expecting UNSAT cannot use the SAT cache entry.
	other := session.check(Obligation{ ...program.obligations[0], kind: .proof })!
	assert !other.cached && other.status == .disproved
	changed := followup_program(code.replace('x >= 0', 'x < 0'), [])!
	answer := session.check(changed.obligations[1])!
	assert answer.status == .unknown && answer.suggestion == ''
	assert answer.counterexample.len == 1
	loop := followup_program('fn count(n int, by int) { mut i := 0; for i < n { i += by } }', [])!
	assert loop.obligations.any(it.candidate == "assert i <= n, 'invariant'"), loop.skipped.str()
	div := followup_program('fn div(x int) int { return 1 / x }', [])!
	assert div.obligations.any(it.candidate == 'assert x != 0')
}

fn test_unsigned_translation_detects_changed_c_semantics() ! {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	for typ in ['u32', 'u64'] {
		expr := '(x & y) + (x ^ y) - x * y'
		source := 'fn mix(x ${typ}, y ${typ}) ${typ} { return ${expr} }'
		translation := prepare_c_translation('mix.v', source)!
		emitted := '${typ} mix(${typ} x, ${typ} y) { return ${expr}; }'
		correct := translation.obligation(emitted)!
		wrong := translation.obligation(emitted.replace('+', '-'))!
		assert check(correct, SolverConfig{ executable: solver })!.status == .proved
		failure := check(wrong, SolverConfig{ executable: solver })!
		assert failure.status == .disproved, failure.str()
	}
}

fn test_only_executable_goals_can_generate_tests() ! {
	source := "module main
fn check(x i8, ok bool) {
	\$if v_proof ? {
		assert ok, 'assertion'
	}
	assert x != -2
}"
	program := followup_program(source, [])!
	assert program.obligations.len == 2, program.skipped.str()
	values := [ModelValue{'x', 'p0', 'i8', '-2'}, ModelValue{'ok', 'p1', 'bool', 'true'}]
	proof := CheckResult{ obligation: program.obligations[0], status: .disproved, counterexample: values }
	assert proof.replay_statement() == none
	runtime := CheckResult{ ...proof, obligation: program.obligations[1] }
	assert runtime.replay_statement() or { '' } == 'check(i8(-2), true)'
	malformed := CheckResult{
		...runtime
		counterexample: [values[0], ModelValue{'ok', 'p1', 'bool', 'true); panic(0)'}]
	}
	assert malformed.replay_statement() == none
	src := 'module main
fn a(x int) int { return x }
fn b(y int) int { return 0 }'
	compare := generate_selected([SourceFile{ file: 'spec.v', source: src, module_name: 'main' }],
		32,
		only:       'b'
		equivalent: 'a'
		replay:     true
	)!
	failure := CheckResult{
		obligation:     compare.obligations.last()
		status:         .disproved
		counterexample: [ModelValue{'y', 'p0', 'int', '1'}]
	}
	assert failure.replay_statement() or { '' } == 'assert b(int(1)) == a(int(1))'
}

struct FollowupResults {
mut:
	statuses []Status
}

fn test_incremental_rechecks_dependencies_before_cached_callers() ! {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	dir := os.join_path(os.vtmp_dir(), 'verify_dependency_' + rand.uuid_v4())
	defer { os.rmdir_all(dir) or {} }
	config := SolverConfig{ executable: solver, cache_dir: dir, incremental: true }
	caller := &Obligation{ function_name: 'caller', dependencies: ['callee'], smtlib: '(set-logic QF_BV)\n(assert false)\n(check-sat)\n' }
	assert check(caller, config)!.status == .proved
	assert check(caller, config)!.cached
	bad := &Obligation{ function_name: 'callee', smtlib: '(set-logic QF_BV)\n(assert true)\n(check-sat)\n' }
	mut seen := &FollowupResults{}
	check_all([bad, caller], config, 2, fn [mut seen] (answer CheckResult) {
		seen.statuses << answer.status
	})!
	assert seen.statuses == [Status.disproved, .unknown]
}
