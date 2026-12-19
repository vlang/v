module verify

import os

// Each program below compiles with V and fails its final assertion at run
// time (the C helper zeroes memory). The verifier must never prove these
// assertions: it may skip the function or report that the goal can fail.

const aliasing_cases = {
	'immutable array stored in a mut field': 'struct H {
mut:
	items []int
}
fn ext(a []int) {
	mut h := H{ items: a }
	h.items[0] = 5
	for {}
}
fn t() {
	a := [1, 2]
	ext(a)
	assert a[0] == 1
}
'
	'immutable map stored in a mut field':   'struct H {
mut:
	m map[int]int
}
fn ext(m map[int]int) {
	mut h := H{ m: m }
	h.m[1] = 5
	for {}
}
fn t() {
	mut m := map[int]int{}
	m[1] = 1
	ext(m)
	assert m[1] == 1
}
'
	'mut array behind an opaque pointer':    'fn C.vaudit_zero(p voidptr, n int)
fn t(mut a []int, p voidptr) {
	if a.len < 1 { return }
	a[0] = 5
	C.vaudit_zero(p, 8)
	assert a[0] == 5
}
'
	'two references to one local':           'fn C.vaudit_zero(p voidptr, n int)
fn t(a &int, b &int) {
	y := *b
	C.vaudit_zero(a, 8)
	assert *b == y
}
'
	'one local passed by reference twice':   'fn C.vaudit_zero(p voidptr, n int)
fn g(a &int, b &int) { C.vaudit_zero(a, 8) }
fn t() {
	mut x := 7
	g(&x, &x)
	assert x == 7
}
'
	'array result with a reference':         'fn C.vaudit_zero(p voidptr, n int)
fn h(a &int) []int {
	C.vaudit_zero(a, 8)
	return []int{}
}
fn t() {
	mut x := 7
	arr := h(&x)
	assert x == 7
}
'
	'address of a whole array':              'fn C.vaudit_zero(p voidptr, n int)
fn t() {
	mut a := [1, 2, 3]
	C.vaudit_zero(&a, 32)
	assert a.len == 3
}
'
}

fn test_aliased_writes_are_never_proved_away() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		eprintln('Skipping aliasing solver checks with ${kind}')
		return
	}
	config := SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
	for label, source in aliasing_cases {
		program := generate_partial('aliasing.c.v', source, 64)!
		if program.skipped.any(it.function_name == 't') { continue }
		goals := program.obligations.filter(it.function_name == 't'
			&& it.description.starts_with('assertion'))
		assert goals.len > 0, label
		for goal in goals {
			assert check(goal, config)!.status != .proved, '${label}: ${goal.description}'
		}
	}
}
