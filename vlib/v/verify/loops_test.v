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
		'fn f() { for i in 0 .. 65 { assert i >= 0 } }',
		'fn f(n u32) { for i in 0 .. n { assert i >= 0 } }',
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
		// `caller` makes an abstract call to the skipped function.
		assert program.functions == 2
		assert program.skipped.len == 1
		assert program.skipped.any(it.function_name == 'inclusive'
			&& it.reason.contains('only exclusive range loops'))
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
		assert program.functions == 2
		assert program.selected_functions == 2
		// No partial query of the over-budget body survives.
		assert program.obligations.all(it.function_name in ['good', 'caller'])
		assert program.obligations.filter(it.function_name == 'caller').all(it.dependencies.len == 0)
		assert program.skipped.len == 1
		assert program.skipped.any(it.function_name == 'over_budget'
			&& it.reason.contains('expansion budget exceeded'))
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

fn test_symbolic_ranges_and_array_iteration_generation() ! {
	for bits in [32, 64] {
		program := generate('symbolic.v', 'fn f(n int) {
			for _ in 0 .. 60 {}
			for i in 0 .. n { assert i >= 0 }
		}', bits)!
		assert program.obligations.filter(it.description.starts_with('symbolic loop expansion')).len == 1
		assert program.obligations.filter(it.description.starts_with('assertion:')).len == 4
		array := generate('array_loop.v', 'fn f(values [3]int) {
			for i, value in values { assert value == values[i] }
			for value in values { assert value == value }
		}', bits)!
		assert array.obligations.filter(it.description.starts_with('assertion:')).len == 6
	}
}

fn test_expanded_loop_control_and_coverage_solver_when_available() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	executable := os.getenv(if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' })
	solver := if executable != '' {
		executable
	} else {
		os.find_abs_path_of_executable(kind.str()) or {
			eprintln('Skipping expanded loop solver tests: install ${kind}')
			return
		}
	}
	config := SolverConfig{ kind: kind, executable: solver, timeout_ms: 5000 }
	for bits in [32, 64] {
		good := generate('loop_good.v', 'fn f(n int) requires n >= 0 && n <= 4 {
			for _ in 0 .. 60 {}
			mut total := 0
			for i in 0 .. n {
				if i == 1 { continue }
				if i == 3 { break }
				total += i
			}
			assert total == if n >= 3 { 2 } else { 0 }
		}', bits)!
		for obligation in good.obligations {
			assert check(obligation, config)!.status == .proved, obligation.description
		}
		nested := generate('loop_nested.v', 'fn f(flag bool) {
			mut total := 0
			for i in 0 .. 3 {
				for j in 0 .. 2 {
					if flag { break }
					total += 1
				}
				if i == 1 { continue }
				total += 10
			}
			assert !flag || total == 20
			assert flag || total == 26
		}', bits)!
		for obligation in nested.obligations {
			assert check(obligation, config)!.status == .proved, obligation.description
		}
		mixed := generate('loop_mixed.v', 'fn f(flag bool) {
			mut total := 0
			for i in 0 .. 2 {
				mut n := 0
				for n < 3 {
					n += 1
					if n == 1 { continue }
					if flag { break }
					total += 1
				}
				if i == 0 { continue }
				total += 10
			}
			assert !flag || total == 10
			assert flag || total == 14
		}', bits)!
		for obligation in mixed.obligations {
			assert check(obligation, config)!.status == .proved, obligation.description
		}
		bounded := generate_partial('loop_bound.v', 'fn f(n int) int ensures result == 0 {
			for _ in 0 .. 60 {}
			for _ in 0 .. n {}
			return min_int
		}', bits)!
		assert bounded.skipped.len == 0
		post := bounded.obligations.last()
		assert post.description.starts_with('postcondition')
		assert check(post, config)!.status == .disproved
		coverage := bounded.obligations.filter(it.description.starts_with('symbolic loop expansion'))
		assert coverage.len == 1
		assert check(coverage[0], config)!.status == .disproved
		early_break := generate('loop_break.v', 'fn f(n int) {
			for _ in 0 .. 63 {}
			for _ in 0 .. n { break }
		}', bits)!
		for obligation in early_break.obligations {
			assert check(obligation, config)!.status == .proved, obligation.description
		}
		array := generate('array_good.v', 'fn f(values []int) requires values.len <= 3 {
			for _ in 0 .. 61 {}
			mut count := 0
			for i, value in values {
				assert value == values[i]
				count += 1
			}
			assert count == values.len
		}', bits)!
		for obligation in array.obligations {
			assert check(obligation, config)!.status == .proved, obligation.description
		}
		bad := generate('loop_bad.v', 'fn f(flag bool) {
			mut total := 0
			for i in 0 .. 3 {
				if flag { break }
				total += 1
			}
			assert total == 3
		}', bits)!
		assert check(bad.obligations.last(), config)!.status == .disproved
	}
}

fn test_loops_over_mutable_arrays_read_the_current_array() ! {
	// V reads the array again on every iteration, so element writes and a
	// reassignment of the same length are visible to later iterations.
	program := generate('mutable_loop.v', 'fn f(mut values []int) {
	for item in values {
		assert item == 0
	}
}
fn g() {
	mut a := [1, 2, 3]
	mut s := 0
	for x in a {
		if x == 1 {
			a[1] = 50
		}
		s += x
	}
	assert s == 54
}
', 64)!
	assert program.functions == 2
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return
	}
	config := SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
	f_goals := program.obligations.filter(it.function_name == 'f' && it.description.starts_with('assertion'))
	assert f_goals.any(check(it, config)!.status == .disproved)
	for goal in program.obligations.filter(it.function_name == 'g' && it.description.starts_with('assertion')) {
		assert check(goal, config)!.status == .proved
	}
}

fn test_range_bounds_that_change_are_read_on_every_iteration() ! {
	// Like V, `for i in 0 .. end` reads a variable bound again before every
	// iteration: after `end = 1` the loop stops.
	program := generate('dynamic_range.v', 'fn f() {
	mut end := 3
	mut c := 0
	for i in 0 .. end {
		end = 1
		c++
	}
	assert c == 1
}
', 64)!
	assert program.functions == 1
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	config := SolverConfig{
		kind:       .z3
		executable: solver
		timeout_ms: 5000
	}
	for goal in program.obligations.filter(it.description.starts_with('assertion')) {
		assert check(goal, config)!.status == .proved
	}
}

fn test_range_bounds_that_v_stores_are_evaluated_once() ! {
	// V stores a bound such as `n - 1` or `a.len - 1` in a temporary before
	// the loop, so changes in the body do not change the iteration count.
	program := generate('stored_range.v', 'fn f() {
	mut n := 3
	mut count := 0
	for _ in 0 .. n - 1 {
		n = 10
		count++
	}
	assert count == 2
}
fn g() {
	mut a := [1, 2, 3]
	mut count := 0
	for _ in 0 .. a.len - 1 {
		if a.len < 6 {
			a << 0
		}
		count++
	}
	assert count == 2
}
', 64)!
	assert program.functions == 2
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	config := SolverConfig{
		kind:       .z3
		executable: solver
		timeout_ms: 5000
	}
	for goal in program.obligations.filter(it.description.starts_with('assertion')) {
		assert check(goal, config)!.status == .proved, goal.description
	}
}
