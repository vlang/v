module verify

import os

fn test_scalar_match_generation() ! {
	program := generate('match.v', 'fn f(x int) {
		mut result := 0
		match x {
			0 { result = 10 }
			1, 2 { result = 20 }
			else { result = 30 }
		}
		assert result >= 10
	}', 64)!
	assert program.functions == 1
	assert program.obligations.len == 1
	assert program.obligations[0].smtlib.contains('(ite ')
}

fn test_scalar_match_unsupported_arms_fail_closed() {
	cases := [
		'fn f(x int) { match x { 0 { assert true } } }',
		'fn f(x int) { match x { 0 ... 3 { assert true } else {} } }',
		'fn f(x u32) { match x { 0 { assert true } else {} } }',
		'fn f(x int) { match x { 0 { for {} } else {} } }',
		'fn f(x int) { match x { 0 { local := 1; assert local == 1 } else {} }; assert local == 1 }',
	]
	for source in cases {
		_ := generate('unsupported_match.v', source, 64) or { continue }
		assert false, source
	}
}

fn test_scalar_match_solver_when_available() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	executable := os.getenv(if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' })
	solver := if executable != '' {
		executable
	} else {
		os.find_abs_path_of_executable(kind.str()) or {
			eprintln('Skipping scalar match solver tests: install ${kind}')
			return
		}
	}
	config := SolverConfig{
		kind: kind
		executable: solver
		timeout_ms: 5000
	}
	for bits in [32, 64] {
		good := generate('match_good.v', 'fn f(x int) {
			mut result := 0
			match x {
				-1 { result = 10 }
				1, 2 { local := x; result = local }
				else { result = 30 }
			}
			assert x != -1 || result == 10
			assert (x != 1 && x != 2) || result == x
			assert x == -1 || x == 1 || x == 2 || result == 30
			value := match x {
				0 { 100 }
				1 { 200 }
				else { 300 }
			}
			assert x != 0 || value == 100
			assert x != 1 || value == 200
			assert x == 0 || x == 1 || value == 300
		}', bits)!
		for obligation in good.obligations {
			result := check(obligation, config)!
			assert result.status == .proved, obligation.description
		}
		bad := generate('match_bad.v', 'fn f(x int) {
			value := match x {
				0 { 1 }
				else { 2 }
			}
			assert value == 1
		}', bits)!
		result := check(bad.obligations.last(), config)!
		assert result.status == .disproved
		early := generate('match_return.v', 'fn f(x int) int
			ensures result == 1 || result == 2
		{
			match x {
				0 { return 1 }
				else {}
			}
			assert x != 0
			return 2
		}', bits)!
		for obligation in early.obligations {
			result := check(obligation, config)!
			assert result.status == .proved, obligation.description
		}
	}
}
