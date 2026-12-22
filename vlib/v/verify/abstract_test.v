module verify

import os

// Calls to functions whose bodies are not verified are abstract: the caller
// checks its arguments and receives a fresh value of the declared result type.

const builtin_signatures = SourceFile{
	file:            'builtin/signatures.v'
	module_name:     'builtin'
	signatures_only: true
	source:          'module builtin
pub fn (s string) starts_with(p string) bool { return false }
pub fn (s string) count(sub string) int { return 0 }
pub fn (mut a array) clear() {}
pub fn (x int) str() string { return "" }
'
}

fn abstract_skip_reason(program Program, name string) string {
	for skipped in program.skipped {
		if skipped.function_name == name { return skipped.reason }
	}
	return ''
}

fn abstract_program(source string) !Program {
	return generate_sources([builtin_signatures, SourceFile{
		file:        'main.v'
		module_name: 'main'
		source:      source
	}], 64)!
}

fn solver_config() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		eprintln('Skipping abstract call solver checks with ${kind}')
		return none
	}
	return SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
}

fn test_builtin_methods_and_c_prototypes_are_abstract_calls() ! {
	program := abstract_program('fn C.rand_u32() u32
fn prefix(s string) bool { return s.starts_with("ab") }
fn total(s string, n i32) i32 { return i32(s.count("a")) + n }
fn random() u32 { return C.rand_u32() }
fn text(x int) int { return x.str().len }
')!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.functions == 4
	assert program.obligations.any(it.function_name == 'total' && it.description.contains('addition'))
}

fn test_calls_to_skipped_functions_do_not_skip_the_caller() ! {
	program := abstract_program('fn hard(xs []string) int {
	assert xs.len > 0, "assertion messages are unsupported"
	return xs.len
}
fn caller(xs []string, d int) int {
	h := hard(xs)
	return h / d
}
')!
	assert abstract_skip_reason(program, 'hard') != ''
	assert abstract_skip_reason(program, 'caller') == ''
	division := program.obligations.filter(it.function_name == 'caller')
	assert division.len > 0
	// The caller's proof does not rely on the skipped callee.
	assert division.all('hard' !in it.dependencies)
}

fn test_abstract_calls_with_ambiguous_results_and_shared_handles() ! {
	program := abstract_program('fn C.value() int
fn C.value() u32
fn ambiguous() int { return C.value() }
fn hard(values map[string]int) int {
	assert values.len >= 0, "assertion messages are unsupported"
	return 0
}
fn sharing() int {
	mut values := map[string]int{}
	values["a"] = 1
	return hard(values)
}
fn C.send(c chan int)
fn handles() {
	c := chan int{cap: 1}
	C.send(c)
}
')!
	// The declarations disagree, so the result is any `int`.
	assert abstract_skip_reason(program, 'ambiguous') == ''
	// V lets a callee write an immutable map through a `mut` field.
	assert abstract_skip_reason(program, 'sharing').contains('maps')
	assert abstract_skip_reason(program, 'handles').contains('channel')
}

fn test_container_results_are_fresh_sequences_at_call_sites() ! {
	program := abstract_program('fn pair(x u8) []u8 { return [x, x] }
fn first(x u8) u8 {
	p := pair(x)
	if p.len > 0 { return p[0] }
	return 0
}
fn greet(name string) string { return "hi " + name }
fn size(name string) int { return greet(name).len }
fn fixed() [2]u8 { return [u8(1), 2]! }
fn wrong() []u8 { return [u8(1)]! }
')!
	assert program.skipped.len == 1, program.skipped.str()
	assert abstract_skip_reason(program, 'wrong').contains('shape')
	assert program.obligations.any(it.function_name == 'first' && it.description.contains('in bounds'))
	assert program.obligations.any(it.function_name == 'greet' && it.description.contains('length'))
}

fn test_mut_arguments_and_receivers_get_fresh_values_after_calls() ! {
	program := abstract_program('struct Counter {
mut:
	n int
}
fn (mut c Counter) bump() { if c.n < 10 { c.n++ } }
fn counted() {
	mut c := Counter{ n: 1 }
	c.bump()
	assert c.n == 1
}
fn cleared(mut b []u8) {
	b.clear()
	assert b.len == 0
}
')!
	assert program.skipped.len == 0, program.skipped.str()
	config := solver_config() or { return }
	for name in ['counted', 'cleared'] {
		goals := program.obligations.filter(it.function_name == name
			&& it.description.contains('assert'))
		assert goals.len == 1, name
		// Only the callee's signature is known, so the old value is gone.
		result := check(goals[0], config)!
		assert result.status == .disproved, name
	}
}
