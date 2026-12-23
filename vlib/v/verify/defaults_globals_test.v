module verify

import os

// Literals whose defaults run code, and methods with a `mut` receiver on
// unmodeled globals.

fn defaults_config() ?SolverConfig {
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

fn defaults_statuses(program Program, name string, config SolverConfig) ![]Status {
	mut result := []Status{}
	for goal in program.obligations.filter(it.function_name == name
		&& it.description.starts_with('assertion')) {
		result << check(goal, config)!.status
	}
	return result
}

const defaults_source = '@[has_globals]
module main
fn new_handle() voidptr
interface Gen {
mut:
	next() u32
}
__global gen &Gen
struct Guarded {
	h voidptr = new_handle()
	n int = 3
}
fn literal(x int) {
	k := x
	g := Guarded{}
	assert g.n == 3
	assert k == x
}
fn local_draw() {
	b := [1, 2]
	_ := gen.next()
	assert b[0] == 1
}
fn literal_writes(mut a []int) {
	if a.len == 0 {
		return
	}
	old := a[0]
	_ := Guarded{}
	assert a[0] == old
}
fn draw_writes(mut a []int) {
	if a.len == 0 {
		return
	}
	old := a[0]
	_ := gen.next()
	assert a[0] == old
}
'

fn test_default_code_and_global_receivers_are_unseen_calls() ! {
	config := defaults_config() or { return }
	program := generate_partial('defaults.v', defaults_source, 64)!
	for name in ['literal', 'local_draw', 'literal_writes', 'draw_writes'] {
		assert program.skipped.all(it.function_name != name), program.skipped.str()
	}
	for name in ['literal', 'local_draw'] {
		statuses := defaults_statuses(program, name, config)!
		assert statuses.len > 0 && statuses.all(it == .proved), name
	}
	for name in ['literal_writes', 'draw_writes'] {
		for status in defaults_statuses(program, name, config)! {
			assert status != .proved, name
		}
	}
}

const defaults_audit_cases = {
	'alias of a struct with computed defaults': 'fn C.vaudit_touch(p voidptr)
fn poke() voidptr
struct Inner {
	p voidptr = poke()
}
type Handle = Inner
struct S {
	h Handle
	n int = 3
}
fn check(mut a []int) {
	if a.len == 0 {
		return
	}
	old := a[0]
	_ := S{}
	assert a[0] == old
}
'
	'append through an unmodeled pointer':      'fn check(mut a []int, h voidptr) {
	old := a.len
	unsafe {
		mut p := &[]int(h)
		p << 5
	}
	assert a.len == old
}
'
	'length of a mut array after unseen code':  'fn grow()
fn check(mut a []int) {
	old := a.len
	grow()
	assert a.len == old
}
'
}

fn test_default_and_append_audit_cases_are_not_proved() ! {
	config := defaults_config() or { return }
	for label, source in defaults_audit_cases {
		program := generate_partial('audit.c.v', source, 64)!
		for status in defaults_statuses(program, 'check', config)! {
			assert status != .proved, label
		}
	}
}
