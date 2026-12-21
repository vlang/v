module verify

import os

// `filter`, `any`, `all`, `count` and `map` with an expression over `it`.

fn predicates_config() ?SolverConfig {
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

fn predicate_statuses(program Program, name string, config SolverConfig) ![]Status {
	mut result := []Status{}
	for goal in program.obligations.filter(it.function_name == name
		&& (it.description.starts_with('assertion') || it.description.contains('overflow'))) {
		result << check(goal, config)!.status
	}
	return result
}

fn test_predicates_over_it_are_checked_for_every_element() ! {
	config := predicates_config() or { return }
	program := generate_partial('predicates.v', "struct Flag {
	name   string
	global bool
}
struct Cmd {
	flags []Flag
}
fn fields(c Cmd, k int) {
	kk := k
	_ := c.flags.filter(it.global)
	_ := c.flags.any(it.name == 'x')
	assert kk == k
}
fn scalars(a []int, k int) {
	kk := k
	_ := a.all(it > 0)
	_ := a.count(it < 5)
	assert kk == k
}
fn overflow(a []int) int {
	return a.count(it + 1 > 0)
}
fn unknown(a []int) {
	if a.len > 0 && a[0] > 0 {
		assert a.any(it > 0)
	}
}
", 64)!
	for name in ['fields', 'scalars', 'overflow', 'unknown'] {
		assert program.skipped.all(it.function_name != name), program.skipped.str()
	}
	for name in ['fields', 'scalars'] {
		statuses := predicate_statuses(program, name, config)!
		assert statuses.len > 0 && statuses.all(it == .proved), name
	}
	// The body is checked for any element value; the result is unknown.
	for name in ['overflow', 'unknown'] {
		for status in predicate_statuses(program, name, config)! {
			assert status != .proved, name
		}
	}
}

fn test_error_values_and_unknown_enum_members() ! {
	config := predicates_config() or { return }
	program := generate_sources([
		SourceFile{
			file:          'm/m.v'
			module_name:   'm'
			is_dependency: true
			source:        "module m
pub enum Mode {
	a
	b
}
pub fn parse(s string) !int {
	if s.len == 0 {
		return error('empty')
	}
	return 1
}
"
		},
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			imports:     {
				'm': 'm'
			}
			source:      "import m
fn forward(s string) !int {
	n := m.parse(s) or { return err }
	return n
}
fn message(s string, k int) int {
	kk := k
	n := m.parse(s) or { return 0 }
	assert kk == k
	return n
}
fn guarded(s string) int {
	if n := m.parse(s) {
		return n
	} else {
		_ := '\${err}'
	}
	assert s.len == 0
	return 0
}
"
		},
	], 64)!
	for name in ['forward', 'message', 'guarded'] {
		assert program.skipped.all(it.function_name != name), program.skipped.str()
	}
	assert predicate_statuses(program, 'message', config)! == [Status.proved]
	// The checked `m.parse` fails exactly for an empty string, and
	// interpolating the error, unseen code, keeps the length.
	assert predicate_statuses(program, 'guarded', config)! == [Status.proved]
}

const predicate_audit_cases = {
	'assignment in a predicate body': 'fn check() {
	mut c := 0
	a := [1, 2, 3]
	b := a.filter(if it > 0 {
		c = c + 1
		true
	} else {
		false
	})
	_ = b
	assert c <= 1
}
'
	'error returned as an option':    "fn parse(s string) !int {
	if s.len == 0 {
		return error('e')
	}
	return 1
}
fn h(s string) ?IError {
	x := parse(s) or { return err }
	_ = x
	return none
}
fn check(s string) int {
	_ := h(s) or { return 0 }
	assert s.len > 0
	return 1
}
"
}

fn test_predicate_and_error_audit_cases_are_not_proved() ! {
	config := predicates_config() or { return }
	for label, source in predicate_audit_cases {
		program := generate_partial('audit.v', source, 64)!
		for status in predicate_statuses(program, 'check', config)! {
			assert status != .proved, label
		}
	}
}
