module verify

import os

fn test_literal_range_loop_generation() ! {
	for bits in [32, 64] {
		program := generate('range.v', 'fn f() {
			mut total := 0
			for i in 0 .. 4 {
				local := i
				total += local
				assert total >= 0
			}
			for _ in 2 .. 2 { total = 99 }
			assert total == 6
		}', bits)!
		assert program.functions == 1
		assert program.obligations.filter(it.description.starts_with('assertion:')).len == 5
	}
}

fn test_literal_range_loop_unsupported_forms_fail_closed() {
	cases := [
		'fn f(n int) { for i in 0 .. n { assert i >= 0 } }',
		'fn f() { for i in 0 .. 65 { assert i >= 0 } }',
		'fn f() { for i in 0 .. 1 { break } }',
		'fn f() { for i in 0 .. 1 { continue } }',
		'fn f() { for i in 0 .. 0 { defer { assert false } } }',
		'fn f() { for i in 0 .. 8 { for j in 0 .. 8 { assert i == j } } }',
		'fn f() { for i in 0 .. 1 { assert i == 0 }; assert i == 0 }',
	]
	for source in cases {
		_ := generate('unsupported_range.v', source, 64) or { continue }
		assert false, source
	}
}

fn test_project_range_loop_rejects_inclusive_syntax() ! {
	for bits in [32, 64] {
		source := 'fn inclusive() { for i in 0 ... 1 { assert i == 0 } }
			fn caller() { inclusive() }
			fn exclusive() { for i in 0 .. 1 { assert i == 0 } }'
		program := generate_partial('ranges.v', source, bits)!
		assert program.functions == 1
		assert program.skipped.len == 2
		assert program.skipped.any(it.function_name == 'inclusive'
			&& it.reason.contains('only exclusive range loops'))
		assert program.skipped.any(it.function_name == 'caller')
		assert program.obligations.len == 1
		assert program.obligations[0].function_name == 'exclusive'
	}
}

fn test_literal_range_loop_solver_when_available() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	executable := os.getenv(if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' })
	solver := if executable != '' {
		executable
	} else {
		os.find_abs_path_of_executable(kind.str()) or {
			eprintln('Skipping range loop solver tests: install ${kind}')
			return
		}
	}
	config := SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
	for bits in [32, 64] {
		good := generate('range_good.v', 'fn f(flag bool) {
			mut total := 0
			for i in 1 .. 4 {
				local := i
				if flag { total += local }
			}
			for _ in 2 .. 2 { total = 99; assert false }
			assert !flag || total == 6
			assert flag || total == 0
		}', bits)!
		for obligation in good.obligations {
			result := check(obligation, config)!
			assert result.status == .proved, obligation.description
		}
		bad := generate('range_bad.v', 'fn f() {
			mut total := 0
			for i in 0 .. 4 { total += i }
			assert total == 5
		}', bits)!
		last := bad.obligations.last()
		assert check(last, config)!.status == .disproved
		// A discarded induction variable still leaves the postcondition to prove.
		discard := generate_partial('discard.v', 'fn f() int ensures result == 0 {
			for _ in 0 .. 1 {}
			return min_int
		}', bits)!
		assert discard.skipped.len == 0
		assert discard.obligations.len == 1
		assert discard.obligations[0].description.starts_with('postcondition')
		assert check(discard.obligations[0], config)!.status == .disproved
		early := generate('range_return.v', 'fn f(flag bool) int {
			for i in 1 .. 3 {
				if flag { assert i == 1; return i }
			}
			return 0
		}', bits)!
		for obligation in early.obligations {
			assert check(obligation, config)!.status == .proved
		}
	}
}

fn test_literal_range_loop_exact_budget_and_partial_rollback() ! {
	for bits in [32, 64] {
		boundary := generate('boundary.v', 'fn f() {
			for i in 0 .. 8 {
				for j in 0 .. 7 { assert i >= 0 && j >= 0 }
			}
		}', bits)!
		assert boundary.functions == 1
		assert boundary.obligations.len == 56
		program := generate_partial('over_budget.v', 'fn good() { assert true }
			fn over_budget() {
				assert true
				for i in 0 .. 8 {
					for j in 0 .. 7 { assert i >= 0 && j >= 0 }
				}
				for k in 0 .. 1 { assert k == 0 }
			}
			fn caller() { over_budget(); assert true }', bits)!
		assert program.functions == 1
		assert program.selected_functions == 1
		assert program.obligations.len == 1
		assert program.obligations[0].function_name == 'good'
		assert program.skipped.len == 2
		assert program.skipped.any(it.function_name == 'over_budget'
			&& it.reason.contains('expansion budget exceeded'))
		assert program.skipped.any(it.function_name == 'caller'
			&& it.reason.contains('over_budget'))
	}
}

fn test_range_loop_bindings_are_scoped_in_project_call_resolution() ! {
	for bits in [32, 64] {
		program := generate_sources([
			SourceFile{
				file:        'client/client.v'
				module_name: 'client'
				imports:     {
					'lim': 'limits'
				}
				source:      'module client
					import limits as lim
					fn value() int
					ensures result == 1
					{ return 1 }
					fn check_calls() {
						assert value() == 1
						assert lim.identity(1) == 1
						for value in 0 .. 1 {
							assert value == 0
							for lim in 0 .. 1 { assert lim == 0 }
						}
						assert value() == 1
						assert lim.identity(1) == 1
					}'
			}
			SourceFile{
				file:          'limits/lib.v'
				module_name:   'limits'
				is_dependency: true
				source:        'module limits
					pub fn identity(x int) int
					ensures result == x
					{ return x }'
			}
		], bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.functions == 3
		last := program.obligations.last()
		assert last.function_name == 'client.check_calls'
		assert 'client.value' in last.dependencies
		assert 'limits.identity' in last.dependencies
		assert last.inputs.filter(it.name.starts_with('result of client.value')).len == 2
		assert last.inputs.filter(it.name.starts_with('result of limits.identity')).len == 2
	}
}
