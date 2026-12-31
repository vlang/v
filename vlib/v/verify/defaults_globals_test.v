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

fn test_float_defaults_keep_precision_and_check_only_omitted_fields() ! {
	config := defaults_config() or { return }
	source := 'struct Scale {
	diff f32 = 16777217.0 - 16777216.0
	early f32 = f32(16777217.0) - f32(16777216.0)
	wide f64 = f32(0.1)
	neg f64 = -(0.25 + 0.5)
	step f64 = 1.0 / 4.0
	gain f64 = 2 * (0.25 + 0.5)
}
struct Wrapper { s Scale }
fn values() {
	s := Scale{}
	assert s.diff == f32(1)
	assert s.early == f32(0)
	assert s.wide == f64(f32(0.1))
	assert s.neg == -0.75
	assert s.step == 0.25
	assert s.gain == 1.5
}
fn preserved(mut a []int) {
	if a.len == 0 { return }
	prev := a[0]
	w := Wrapper{}
	assert w.s.diff == f32(1)
	assert w.s.wide != 0.1
	assert a[0] == prev
}
struct Fraction { x f64 = 1.0 / (0.25 - 0.25) }
struct Nested { f Fraction }
fn override() {
	n := Nested{f: Fraction{x: 0.5}}
	assert n.f.x == 0.5
}
fn omitted() f64 {
	n := Nested{}
	return n.f.x
}
fn rounding() {
	s := Scale{step: 0.5}
	assert s.wide == 0.1
}'
	for bits in [32, 64] {
		program := generate_partial('defaults.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion:')).len == 11
		mut failures := []string{}
		for goal in program.obligations {
			if goal.description.starts_with('floating-point divisor is nonzero:') {
				assert goal.function_name in ['values', 'preserved', 'omitted']
			}
			result := check(goal, config)!
			if result.status == .disproved {
				failures << goal.function_name
			} else {
				assert result.status == .proved, '${bits}: ${goal.function_name}: ${goal.description}: ${result.detail}'
			}
		}
		failures.sort()
		assert failures == ['omitted', 'rounding']
	}
}

fn test_float_default_with_a_call_keeps_unseen_effects() ! {
	config := defaults_config() or { return }
	program := generate_partial('calls.v', 'fn read() f64
struct Computed { x f64 = f64(read()) + 0.25 }
fn check(mut a []int) {
	if a.len == 0 { return }
	prev := a[0]
	s := Computed{}
	assert s.x == 0.0
	assert a[0] == prev
}', 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert defaults_statuses(program, 'check', config)! == [Status.disproved, .disproved]
}

fn test_mixed_float_defaults_round_operands_before_arithmetic() ! {
	config := defaults_config() or { return }
	source := 'struct Mixed {
	narrow f64 = f32(16777216) + 1.0
	wide f64 = f64(1) + f32(16777216)
	diff f32 = 16777217.0 - f32(16777216)
	group f64 = f32(1) * (16777217.0 - 16777216.0)
	nested f64 = (f32(16777216) + 1.0) - 16777217.0
	fraction f64 = f32(1) / (f64(16777217) - f32(16777216))
}
struct Outer { m Mixed }
fn locals() {
	x := f32(16777216) + 1.0
	y := f32(16777216) + f64(1)
	assert x == f32(16777216)
	assert y == 16777217.0
}
fn values(mut a []int) {
	if a.len == 0 { return }
	prev := a[0]
	s := Outer{}
	assert a[0] == prev
	assert s.m.narrow == 16777216.0
	assert s.m.wide == 16777217.0
	assert s.m.diff == f32(0)
	assert s.m.group == 1.0
	assert s.m.nested == 0.0
	assert s.m.fraction == 1.0
}
struct Tiny {
	narrow f64 = f32(1) / 1.0e-50
	wide f64 = f32(1) / f64(1.0e-50)
}
fn omitted() f64 {
	s := Tiny{}
	return s.narrow
}
fn override() {
	s := Tiny{narrow: 0.5}
	assert s.narrow == 0.5
	assert s.wide > 1.0
}
fn wrong() {
	s := Mixed{}
	assert s.narrow == s.wide
}'
	for bits in [32, 64] {
		program := generate_partial('mixed.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion:')).len == 12
		assert program.obligations.filter(it.description.starts_with('floating-point divisor is nonzero:')).len == 5
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				failures << goal.function_name
			} else {
				assert result.status == .proved, '${bits}: ${goal.function_name}: ${goal.description}: ${result.detail}'
			}
		}
		failures.sort()
		assert failures == ['omitted', 'wrong']
	}
}
