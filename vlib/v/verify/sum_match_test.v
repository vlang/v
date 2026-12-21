module verify

import os

// Matches over sum type values, `none` comparisons of option calls and
// `unsafe { p }` of unmodeled locals.

fn sum_match_config() ?SolverConfig {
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

fn sum_match_statuses(program Program, name string, config SolverConfig) ![]Status {
	mut result := []Status{}
	for goal in program.obligations.filter(it.function_name == name
		&& it.description.starts_with('assertion')) {
		result << check(goal, config)!.status
	}
	return result
}

const sum_match_source = 'struct Null {}
struct Pt {
	x int
}
type Val = Null | Pt | int | string
fn find(x int) ?int {
	if x > 0 {
		return x
	}
	return none
}
fn size(v Val) int {
	return match v {
		Null { 0 }
		Pt { v.x }
		int { v }
		string { v.len }
	}
}
fn narrow(v Val, k int) {
	match v {
		int {
			assert v == v
		}
		string {
			assert v.len >= 0
		}
		else {
			assert k == k
		}
	}
}
fn present(x int) bool {
	k := x
	r := find(x) != none
	assert k == x
	return r
}
fn wrong_arm(v Val) {
	match v {
		int {
			assert v > 0
		}
		else {}
	}
}
fn pick(v Val) int {
	n := match v {
		int { 1 }
		else { 2 }
	}
	assert n == 1
	return n
}
'

fn test_sum_type_matches_bind_the_variant() ! {
	config := sum_match_config() or { return }
	program := generate_partial('sum.v', sum_match_source, 64)!
	for name in ['size', 'narrow', 'present', 'wrong_arm', 'pick'] {
		assert program.skipped.all(it.function_name != name), program.skipped.str()
	}
	for name in ['narrow', 'present'] {
		statuses := sum_match_statuses(program, name, config)!
		assert statuses.len > 0 && statuses.all(it == .proved), name
	}
	// The variant has any value of its type, and any arm can run.
	for name in ['wrong_arm', 'pick'] {
		for status in sum_match_statuses(program, name, config)! {
			assert status != .proved, name
		}
	}
}

fn test_match_arm_jumps_and_selective_imports_are_not_trusted() ! {
	config := sum_match_config() or { return }
	program := generate_partial('jump.v', 'struct Pt {
	x u8
}
struct Qt {
	x int
}
type Val = Pt | Qt
fn (p Pt) m() u8 {
	return p.x
}
fn (v Val) m() int {
	return 1000
}
fn check(v Val) {
	for {
		match v {
			Pt { break }
			else { return }
		}
	}
	assert v.m() <= 255
}
', 64)!
	for status in sum_match_statuses(program, 'check', config)! {
		assert status != .proved
	}
	imported := generate_sources([
		SourceFile{
			file:          'm/m.v'
			module_name:   'm'
			is_dependency: true
			source:        'module m
pub struct Foo {
pub:
	x int
}
'
		},
		SourceFile{
			file:        'a.v'
			module_name: 'main'
			imports:     {
				'm': 'm'
			}
			source:      'import m { Foo }
fn check(v Foo) {
	assert v.x <= 255
}
'
		},
		SourceFile{
			file:        'b.v'
			module_name: 'main'
			source:      'struct Foo {
	x u8
}
fn other() int {
	return 1
}
'
		},
	], 64)!
	for status in sum_match_statuses(imported, 'check', config)! {
		assert status != .proved
	}
}

fn test_string_matches_and_generic_comparisons() ! {
	config := sum_match_config() or { return }
	program := generate_partial('strings.v', "fn level(tag string) int {
	n := match tag {
		'debug' { 1 }
		'info', 'notice' { 2 }
		else { 0 }
	}
	if tag == 'info' {
		assert n == 2
	}
	if tag.len > 6 {
		assert n == 0
	}
	return n
}
fn wrong(tag string) {
	n := match tag {
		'a' { 1 }
		else { 0 }
	}
	assert n == 1
}
struct Item[T] {
	value T
}
fn find[T](items []Item[T], value T, k int) {
	kk := k
	for item in items {
		if item.value == value {
			return
		}
	}
	assert kk == k
}
", 64)!
	for name in ['level', 'wrong', 'find'] {
		assert program.skipped.all(it.function_name != name), program.skipped.str()
	}
	for name in ['level', 'find'] {
		statuses := sum_match_statuses(program, name, config)!
		assert statuses.len > 0 && statuses.all(it == .proved), name
	}
	for status in sum_match_statuses(program, 'wrong', config)! {
		assert status != .proved
	}
}

const overload_audit_cases = {
	'string field after unseen code': 'struct Foo {
	p &u8
}
fn touch(a Foo) {
	unsafe {
		*a.p = 122
	}
}
struct S {
	name string
}
fn check(a Foo, s S) {
	if s.name.len > 0 && s.name[0] == 97 {
		touch(a)
		assert s.name[0] == 97
	}
}
'
	'overload with & receivers':      'struct Inner {
	p voidptr
	k int
}
fn (x &Inner) == (y &Inner) bool {
	unsafe {
		mut m := &Inner(x)
		m.k = 5
	}
	return true
}
fn check() {
	a := Inner{}
	k0 := a.k
	_ = a == a
	assert a.k == k0
}
'
}

fn test_overload_and_string_field_audit_cases_are_not_proved() ! {
	config := sum_match_config() or { return }
	for label, source in overload_audit_cases {
		program := generate_partial('audit.v', source, 64)!
		for status in sum_match_statuses(program, 'check', config)! {
			assert status != .proved, label
		}
	}
}
