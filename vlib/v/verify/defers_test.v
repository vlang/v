module verify

import os

fn test_function_defer_generation() ! {
	program := generate('defer.v', 'fn f() {
		mut value := 0
		defer { assert value == 1 }
		value = 1
	}', 64)!
	assert program.functions == 1
	assert program.obligations.len == 1
	assert !program.obligations[0].smtlib.contains('(assert false)')
	assert program.obligations[0].description.starts_with('assertion:')
}

fn test_unsupported_defers_fail_closed() {
	cases := [
		'fn f(flag bool) { if flag { defer { assert true } } }',
		'fn f() { defer(fn) { assert true } }',
		'fn f() { defer { return } }',
		'fn f() { defer { for {} } }',
		'fn f() { return; defer { for {} } }',
	]
	for source in cases {
		_ := generate('unsupported_defer.v', source, 64) or { continue }
		assert false, source
	}
}

fn test_function_defer_solver_when_available() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	executable := os.getenv(if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' })
	solver := if executable != '' {
		executable
	} else {
		os.find_abs_path_of_executable(kind.str()) or {
			eprintln('Skipping defer solver tests: install ${kind}')
			return
		}
	}
	config := SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
	for bits in [32, 64] {
		good := generate('defer_good.v', 'fn f(flag bool) int
			ensures result == 1 || result == 2
		{
			if flag { return 1 }
			mut value := 2
			defer { assert value == 9 }
			defer { value = 9 }
			return value
		}', bits)!
		for obligation in good.obligations {
			result := check(obligation, config)!
			assert result.status == .proved, obligation.description
		}
		late := generate('defer_late.v', 'fn f(flag bool) {
			mut value := 0
			defer { assert value == 1 }
			value = 1
			if flag { return }
			value = 2
			defer { assert value == 2; value = 1 }
		}', bits)!
		assert late.obligations.len == 3
		for obligation in late.obligations {
			result := check(obligation, config)!
			assert result.status == .proved, obligation.description
		}
		late_bad := generate('defer_late_bad.v', 'fn f(flag bool) {
			mut value := 0
			defer { assert value == 1 }
			value = 1
			if flag { return }
			value = 2
			defer { assert value == 3; value = 1 }
		}', bits)!
		assert late_bad.obligations.len == 3
		assert check(late_bad.obligations[0], config)!.status == .proved
		assert check(late_bad.obligations[1], config)!.status == .disproved
		assert check(late_bad.obligations[2], config)!.status == .proved

		call := defer_call_program(bits)!
		last := call.obligations.last()
		assert last.inputs.filter(it.name.starts_with('result of identity')).len == 1
		result_call := check(last, config)!
		assert result_call.status == .disproved
		assert result_call.detail.contains('result of identity')

		combined := generate('defer_range_match.v', 'fn f(flag bool) {
			mut value := 0
			defer {
				for i in 0 .. 2 { value += i }
				assert value == 1
			}
			value = match flag {
				true { 1 }
				else { 1 }
			}
			value = value - 1
		}', bits)!
		assert combined.obligations.filter(it.description.starts_with('assertion:')).len == 1
		for obligation in combined.obligations {
			assert check(obligation, config)!.status == .proved, obligation.description
		}

		// Every exit must snapshot the return value before the two defers run.
		source := 'fn choose(stop bool) int
			ensures !stop || result == 1
			ensures stop || result == 3
		{
			mut total := 0
			defer { assert total == 9 }
			defer { total = 9 }
			for i in 1 .. 3 {
				total += i
				match stop {
					true { return total }
					else {}
				}
			}
			return total
		}'
		exits := generate_partial('exits.v', source, bits)!
		assert exits.skipped.len == 0, exits.skipped.str()
		assert exits.obligations.filter(it.description.starts_with('postcondition')).len == 6
		assert exits.obligations.filter(it.description.starts_with('assertion:')).len == 3
		for obligation in exits.obligations {
			assert check(obligation, config)!.status == .proved, obligation.description
		}
		changed := generate_partial('changed.v', source.replace('total = 9', 'total += 8'), bits)!
		assert changed.skipped.len == 0, changed.skipped.str()
		checks := changed.obligations.filter(it.description.starts_with('assertion:'))
		assert checks.len == 3
		assert check(checks[0], config)!.status == .proved
		assert check(checks[1], config)!.status == .proved
		assert check(checks[2], config)!.status == .disproved

		bad := generate('defer_bad.v', 'fn f() {
			mut value := 0
			defer { assert value == 1 }
			value = 2
		}', bits)!
		result := check(bad.obligations.last(), config)!
		assert result.status == .disproved
	}
}

fn defer_call_program(bits int) !Program {
	return generate('defer_call.v', 'fn identity(x int) int
		ensures result == x
		{ return x }
		fn f(x int) {
			defer { assert identity(x) == 0 }
		}', bits)
}

fn test_defer_validation_does_not_emit_call_results() ! {
	for bits in [32, 64] {
		program := defer_call_program(bits)!
		assert program.functions == 2
		assert program.obligations.len == 2
		last := program.obligations.last()
		assert last.function_name == 'f'
		assert last.inputs.len == 2
		assert last.inputs.filter(it.name.starts_with('result of identity')).len == 1
		assert last.smtlib.count('(declare-fun c') == 1
		assert 'identity' in last.dependencies
	}
}

fn test_defer_validation_keeps_constant_initializer_checks() ! {
	for bits in [32, 64] {
		program := generate_partial('defer_constant.v', 'const table = [10, 20]
			const selected = table[1]
			fn unreachable() {
				return
				defer { assert selected == 20 }
			}
			fn reachable() {
				defer { assert selected == 20 }
			}', bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.functions == 2
		unreachable := program.obligations.filter(it.function_name == 'unreachable')
		assert unreachable.len == 1
		assert unreachable[0].description.contains('element index is in bounds')
		assert unreachable[0].smtlib.contains('(assert true)')
		reachable := program.obligations.filter(it.function_name == 'reachable')
		assert reachable.len == 2
		assert reachable[0].description.contains('element index is in bounds')
		assert reachable[1].description.starts_with('assertion:')
		assert reachable[1].smtlib.contains('(set-logic QF_AUFBV)')
	}
}

fn test_defer_range_expansion_shares_function_budget() ! {
	for bits in [32, 64] {
		boundary := generate('defer_range_boundary.v', 'fn f() {
			defer {
				for i in 0 .. 32 { assert i >= 0 }
			}
		}', bits)!
		assert boundary.functions == 1
		// 32 validation steps and 32 execution steps; only execution
		// contributes obligations.
		assert boundary.obligations.len == 32
		program := generate_partial('defer_range_over_budget.v', 'fn bad() {
			assert true
			defer {
				for i in 0 .. 33 { assert i >= 0 }
			}
		}
		fn good() { assert true }', bits)!
		assert program.functions == 1
		assert program.skipped.len == 1
		assert program.skipped[0].function_name == 'bad'
		assert program.skipped[0].reason.contains('expansion budget exceeded')
		assert program.obligations.len == 1
		assert program.obligations[0].function_name == 'good'
	}
}
