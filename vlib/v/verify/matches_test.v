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
		'fn f(x bool) { match x { true { assert true } } }',
		'fn f(x int, n int) { match x { 0 ... n { assert true } else {} } }',
		'fn f(x f64) { match x { 0 { assert true } else {} } }',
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
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
	for bits in [32, 64] {
		ranges := generate_partial('range_match.v', 'type Delta = int in -3..3
fn classify(x Delta) {
	value := match x {
		-3 ... -1 { -1 }
		0 { 0 }
		1 ... 3 { 1 }
	}
	assert (value == -1) == (x < 0)
	assert (value == 1) == (x > 0)
}
fn high(x u8) {
	match x {
		0, 128 ... 255 { assert x == 0 || x >= 128 }
		else { assert x > 0 && x < 128 }
	}
}', bits)!
		assert ranges.obligations.any(it.description.starts_with('match covers'))
		assert ranges.obligations.filter(it.description.starts_with('assertion')).len == 4
		for obligation in ranges.obligations {
			assert check(obligation, config)!.status == .proved, obligation.description
		}
		gap := generate('gap.v', 'fn gap(x int) { match x { 0 ... 3 { assert true } } }', bits)!
		assert gap.obligations[0].description.starts_with('match covers')
		assert check(gap.obligations[0], config)!.status == .disproved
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
		boolean := generate('match_bool.v', 'fn f(flag bool) {
			value := match flag {
				true { false }
				else { true }
			}
			assert value == !flag
		}', bits)!
		assert boolean.obligations.len == 1
		assert check(boolean.obligations[0], config)!.status == .proved
		bad_boolean := generate('match_bool_bad.v', 'fn f(flag bool) {
			value := match flag {
				true { false }
				else { true }
			}
			assert value
		}', bits)!
		assert bad_boolean.obligations.len == 1
		assert check(bad_boolean.obligations[0], config)!.status == .disproved
		mutation := generate('match_mutation.v', 'fn f(x int) {
			mut changed := 0
			value := match x {
				0 { changed = 1; 10 }
				else { changed = 2; 20 }
			}
			assert x != 0 || value == 10
			assert x == 0 || value == 20
			assert x != 0 || changed == 1
			assert x == 0 || changed == 2
		}', bits)!
		assert mutation.obligations.len == 4
		for obligation in mutation.obligations {
			assert check(obligation, config)!.status == .proved, obligation.description
		}
		bad := generate('match_bad.v', 'fn f(x int) {
			value := match x {
				0 { 1 }
				else { 2 }
			}
			assert value == 1
		}', bits)!
		assert check(bad.obligations.last(), config)!.status == .disproved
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

fn test_scalar_match_subject_call_is_evaluated_once() ! {
	for bits in [32, 64] {
		program := generate('match_call.v', 'fn subject(x int) int
			ensures result == x
			{ return x }
			fn f(x int) {
				value := match subject(x) {
					0 { 10 }
					1 { 20 }
					else { 30 }
				}
				assert value >= 10
			}', bits)!
		assert program.functions == 2
		assert program.obligations.len == 2
		last := program.obligations.last()
		assert last.function_name == 'f'
		assert last.inputs.filter(it.name.starts_with('result of subject')).len == 1
		assert 'subject' in last.dependencies
	}
}

fn test_scalar_match_constant_initializer_is_rejected() ! {
	for bits in [32, 64] {
		program := generate_partial('match_constant.v', 'const selected = match 1 {
				1 { 10 }
				else { 20 }
			}
			fn bad() { assert selected == 10 }
			fn good() { assert true }', bits)!
		assert program.functions == 1, program.str()
		assert program.skipped.len == 1
		assert program.skipped[0].function_name == 'bad'
		assert program.skipped[0].reason.contains('match inside constant initializers')
		assert program.obligations.len == 1
		assert program.obligations[0].function_name == 'good'
	}
}
