module verify

import os

// Calls through function-typed parameters and neutral function attributes.

fn function_values_config() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return none
	}
	return SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 10000
	}
}

fn function_value_statuses(program Program, name string, config SolverConfig) ![]Status {
	mut result := []Status{}
	for goal in program.obligations.filter(it.function_name == name
		&& it.description.starts_with('assertion')) {
		result << check(goal, config)!.status
	}
	return result
}

fn test_calls_through_function_parameters_are_abstract_calls() ! {
	config := function_values_config() or { return }
	program := generate_partial('values.v', '@[no_profile; no_trace; reused]
fn apply(f fn (int) int, x int) int {
	k := x
	y := f(x)
	assert k == x
	return y
}
fn count(a []int, predicate fn (x int) bool) int {
	mut n := 0
	for x in a {
		if predicate(x) {
			n++
		}
	}
	return n
}
fn local(f fn ()) {
	b := [1, 2]
	f()
	assert b[0] == 1
}
', 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert function_value_statuses(program, 'apply', config)! == [Status.proved]
	assert function_value_statuses(program, 'local', config)! == [Status.proved]
}

fn test_function_values_can_write_exposed_memory() ! {
	config := function_values_config() or { return }
	for label, source in {
		'mut array parameter': 'fn check(mut a []int, f fn ()) {
	if a.len == 0 {
		return
	}
	old := a[0]
	f()
	assert a[0] == old
}
'
		'escaped local':       'fn keep(p voidptr)
fn check(f fn ()) {
	mut x := 1
	keep(voidptr(&x))
	f()
	assert x == 1
}
'
		'mut argument':        'fn check(f fn (mut a []int)) {
	mut b := [1, 2]
	f(mut b)
	assert b[0] == 1
}
'
	} {
		program := generate_partial('values.v', source, 64)!
		for status in function_value_statuses(program, 'check', config)! {
			assert status != .proved, label
		}
	}
}

const function_value_audit_cases = {
	'mut argument kept by the callee': 'fn check(cb1 fn (mut b []int), cb2 fn ()) {
	mut buf := [1, 2]
	cb1(mut buf)
	if buf.len == 0 {
		return
	}
	x := buf[0]
	cb2()
	assert buf[0] == x
}
'
	'shadowed function name':          'fn helper(x int) int
	ensures
		result > x
{
	g := fn (a int) int {
		return a - 1
	}
	return g(x)
}
fn check(x int) {
	if x > 1000 {
		helper := 3
		_ = helper
	}
	y := helper(5)
	assert y > 5
}
'
}

fn test_function_value_audit_cases_are_not_proved() ! {
	config := function_values_config() or { return }
	for label, source in function_value_audit_cases {
		program := generate_partial('audit.v', source, 64)!
		for status in function_value_statuses(program, 'check', config)! {
			assert status != .proved, label
		}
	}
	shared := generate_partial('shared.v', 'fn check(mut buf []int, cb fn () ?[]int) {
	r := cb() or { return }
	if r.len == 0 || buf.len == 0 {
		return
	}
	x := r[0]
	buf[0] = 1
	assert r[0] == x
}
', 64)!
	assert shared.skipped.len == 0, shared.skipped.str()
	for goal in shared.obligations.filter(it.description.starts_with('assertion')) {
		assert check(goal, config)!.status != .proved, goal.description
	}
}
