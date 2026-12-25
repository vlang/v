module verify

import os

// Destructured abstract calls, raw pointer reads and `is` checks.

fn destructuring_config() ?SolverConfig {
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

fn destructuring_statuses(program Program, name string, config SolverConfig) ![]Status {
	mut result := []Status{}
	for goal in program.obligations.filter(it.function_name == name
		&& it.description.starts_with('assertion')) {
		result << check(goal, config)!.status
	}
	return result
}

const destructuring_library = "module m
pub fn pair(x int) (int, string) {
	return x, ''
}
pub fn wipe(mut a []int) (int, int) {
	a[0] = 5
	return 1, 2
}
"

fn destructuring_program(main_source string) !Program {
	return generate_sources([
		SourceFile{
			file:          'm/m.v'
			module_name:   'm'
			source:        destructuring_library
			is_dependency: true
		},
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			imports:     {
				'm': 'm'
			}
			source:      'import m\n' + main_source
		},
	], 64)!
}

fn test_destructured_abstract_calls_pointer_reads_and_type_checks() ! {
	config := destructuring_config() or { return }
	program := destructuring_program('struct Null {}
type Val = Null | int
fn results(x int) {
	k := x
	a, s := m.pair(x)
	_ := a
	assert k == x && s.len >= 0
}
fn reads(s string, p &u8) {
	if s.len == 0 {
		return
	}
	c := unsafe { s.str[0] }
	d := unsafe { p[3] }
	assert c <= 255
	assert d <= 255
}
fn checks(v Val, k int) {
	if v is Null {
		return
	}
	assert k == k
}
')!
	for name in ['results', 'reads', 'checks'] {
		assert program.skipped.all(it.function_name != name), program.skipped.str()
		statuses := destructuring_statuses(program, name, config)!
		assert statuses.len > 0 && statuses.all(it == .proved), name
	}
}

fn test_destructured_effects_and_smart_casts_are_not_trusted() ! {
	config := destructuring_config() or { return }
	program := destructuring_program('fn check(mut a []int) {
	if a.len == 0 {
		return
	}
	x := a[0]
	_, _ := m.wipe(mut a)
	assert a[0] == x
}
')!
	for status in destructuring_statuses(program, 'check', config)! {
		assert status != .proved
	}
	smart := generate_partial('smart.v', "struct Circle {
	r int
}
type Shape = Circle | int
fn (s Shape) name() int {
	return 1
}
fn (c Circle) name() string {
	return 'circle'
}
fn check(s Shape) int {
	if s is Circle {
		return s.name().len
	}
	return 0
}
", 64)!
	// Either method can be the one that runs, so nothing is known about the result.
	assert smart.skipped.len == 0, smart.skipped.str()
	assert !smart.obligations.any(it.function_name == 'check' && it.dependencies.len > 0)
}

fn test_mutable_destructured_arrays_can_share_a_buffer() ! {
	program := generate_partial('shared.v', 'fn two() ([]int, []int) {
	mut x := [1, 2]
	x << 3
	return x, x
}
fn check() {
	mut a, b := two()
	if a.len > 0 && b.len > 0 {
		old := b[0]
		a[0] = 7
		assert b[0] == old
	}
}
', 64)!
	assert program.skipped.len == 0, program.skipped.str()
	goals := program.obligations.filter(it.function_name == 'check'
		&& it.description.starts_with('assertion'))
	assert goals.len == 1
	config := destructuring_config() or { return }
	assert check(goals[0], config)!.status != .proved
}
