module verify

import os

// Returned error values, `or` blocks of several statements and conversions
// of integer literals and unmodeled values.

fn failures_config() ?SolverConfig {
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

const failing_functions = 'struct Eof { Error }
fn read(n int) !int {
	if n == 0 { return Eof{} }
	return n
}
fn stop() ! { return Eof{} }
fn may(n int) !int {
	if n < 0 { return error("neg") }
	return n
}
'

fn failure_statuses(source string, config SolverConfig) ![]Status {
	program := generate_partial('failures.v', failing_functions + source, 64)!
	assert program.skipped.len == 0, program.skipped.str()
	mut statuses := []Status{}
	for goal in program.obligations.filter(it.description.starts_with('assertion')
		|| it.description.contains('returns on every path')) {
		statuses << check(goal, config)!.status
	}
	return statuses
}

fn test_returning_a_struct_from_a_scalar_result_function_fails() ! {
	config := failures_config() or { return }
	assert failure_statuses('fn success(n int) {
	r := read(n) or { return }
	assert r == n
	assert n != 0
}
fn failure() {
	r := read(0) or { 7 }
	assert r == 7
	assert r == 0
}
fn nothing() {
	mut x := 0
	stop() or { x = 1 }
	assert x == 1
	assert x == 0
}
', config)! == [Status.proved, .proved, .proved, .disproved, .proved, .disproved]
}

fn test_handlers_with_several_statements() ! {
	config := failures_config() or { return }
	assert failure_statuses('fn value(n int) {
	mut seen := 0
	x := may(n) or {
		seen = 1
		_ = n
		-1
	}
	assert seen == 0 || x == -1
	assert seen == 0
}
fn leave(n int) int {
	x := may(n) or {
		_ = n
		return 7
	}
	assert x >= 0
	return x
}
fn quit(n int) {
	x := may(n) or {
		_ = n
		exit(1)
	}
	assert x == n
}
fn jumps() {
	mut sum := 0
	for i in 0 .. 4 {
		x := may(i - 1) or {
			sum += 10
			continue
		}
		sum += x
	}
	assert sum == 13
	mut k := 0
	for i in 0 .. 4 {
		may(1 - i) or {
			k = i
			break
		}
	}
	assert k == 2
	assert k == 3
}
fn discard(n int) {
	mut hits := 0
	may(n) or {}
	may(-1) or { hits++ }
	assert hits == 1
	may(n) or { hits = 5 }
	assert hits == 1
}
', config)! == [Status.proved, .disproved, .proved, .proved, .proved, .proved, .disproved, .proved,
		.disproved]
}

fn test_complementary_compile_time_returns() ! {
	config := failures_config() or { return }
	assert failure_statuses('fn both() int {
	$if foo ? { return 1 }
	$if !foo ? { return 2 }
}
fn gap() int {
	$if foo ? { return 1 }
	$if !bar ? { return 2 }
}
', config)! == [Status.proved, .disproved]
}

fn test_integer_literals_convert_to_exact_floats() ! {
	config := failures_config() or { return }
	assert failure_statuses('fn zero() f64 { return 0 }
fn literals() {
	mut z := 1.5
	z = -3
	assert z == -3.0
	z *= 2
	assert z == -6.0
	assert z == 6.0
}
', config)! == [Status.proved, .proved, .disproved]
	program := generate_partial('inexact.v', 'fn big() f32 { return 16777217 }', 64)!
	assert program.skipped.len == 1
}

fn test_unmodeled_values_convert_to_unknown_scalars() ! {
	config := failures_config() or { return }
	assert failure_statuses('fn number() int { return C.errno }
fn repeated() {
	mut x := 0
	x = C.errno
	assert x == x
	assert x == 0
}
', config)! == [Status.proved, .disproved]
}

fn test_a_jump_out_of_a_handler_restores_an_outer_err() ! {
	config := failures_config() or { return }
	assert failure_statuses('fn check() {
	err := 5
	mut n := 0
	for i in 0 .. 3 {
		may(-1) or {
			n = i + 1
			break
		}
	}
	assert err == 5
	assert n == 1
	assert n == 0
}
',
		config)! == [Status.proved, .proved, .disproved]
}

fn test_elements_of_fixed_array_results() ! {
	config := failures_config() or { return }
	assert failure_statuses('fn three() [3]int { return [1, 2, 3]! }
fn check() {
	x := three()
	y := x[2]
	assert y == x[2]
	assert y == 3
}
',
		config)! == [Status.proved, .disproved]
}
