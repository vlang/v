module verify

import os

fn test_function_defer_generation() ! {
	program := generate('defer.v', 'fn f() {
		mut value := 0
		defer { assert value == 1 }
		value = 1
	}', 64)!
	assert program.functions == 1
	assert program.obligations.len == 2
	assert program.obligations[0].smtlib.contains('(assert false)')
	assert program.obligations[1].description.starts_with('assertion:')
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
		kind: kind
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
			defer { value = 1 }
		}', bits)!
		for obligation in late.obligations {
			result := check(obligation, config)!
			assert result.status == .proved, obligation.description
		}
		bad := generate('defer_bad.v', 'fn f() {
			mut value := 0
			defer { assert value == 1 }
			value = 2
		}', bits)!
		result := check(bad.obligations.last(), config)!
		assert result.status == .disproved
	}
}
