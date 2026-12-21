module verify

import os

const recursive_count = 'fn count(n int) int
	requires n >= 0
	ensures result == n
{
	if n == 0 { return 0 }
	return count(n - 1) + 1
}'

fn test_induction_is_local_and_callers_depend_on_all_obligations() ! {
	for bits in [32, 64] {
		program := generate_sources([SourceFile{
			file:        'count.v'
			module_name: 'numbers'
			source:      recursive_count + '\nfn caller() { assert count(3) == 3 }'
		}], bits)!
		assert program.functions == 2, program.skipped.str()
		checks := program.obligations.filter(it.description.starts_with('recursive call decreases'))
		assert checks.len == 1
		assert checks[0].function_name == 'numbers.count'
		assert checks[0].dependencies.len == 0
		assert checks[0].inputs.all(!it.name.contains('result of'))
		assert program.obligations.last().dependencies == ['numbers.count']
	}
}

fn test_mutable_sequence_unsupported_forms_do_not_leak_proofs() ! {
	for source in [
		'fn f(values []int) { mut other := values; other[0] = 1 }',
		'fn f() { mut a := [1]; mut b := [2]; b = a }',
		'fn f() { mut a := [1]; b := (a); a[0] = 2; assert b[0] == 1 }',
		'fn f() { mut a := [1]!; a << 2 }',
		'fn f() { mut a := [1]; a[0] = false }',
		'fn f() { mut a := [1]; a << [2] }',
		'fn f() { mut s := "x"; s[0] = u8(65) }',
		'fn f() { mut s := "x"; for _ in 0 .. 10 { s += s } }',
		'fn f() { mut a := [1]; x := if true { a << 2; 1 } else { 2 } }',
	] {
		program := generate_partial('unsupported.v', source, 64)!
		assert program.functions == 0, source
		assert program.skipped.len == 1, source
		assert program.obligations.len == 0, source
	}
}

fn test_recursion_and_sequence_proofs_with_solver() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	path := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		eprintln('Skipping mutation and recursion solver tests: install ${kind}')
		return
	}
	mut solver := new_solver(SolverConfig{ kind: kind, executable: path, timeout_ms: 5000 })!
	for bits in [32, 64] {
		for source in [
			recursive_count,
			'fn pair(n int) (value int, positive bool)
				requires n >= 0
				ensures value == n
				ensures positive == (n > 0)
			{
				if n == 0 { return 0, false }
				previous, _ := pair(n - 1)
				return previous + 1, true
			}
			fn caller() {
				value, positive := pair(3)
				assert value == 3
				assert positive
			}',
			'fn down(flag bool, n u8) { if n > 0 { down(flag,n-1) } }',
			'fn f(flag bool) {
				mut items := []int{}
				items << 3
				items[0] += 2
				if flag { items << 7 } else { items[0] = 4 }
				assert !flag || items.len == 2
				assert !flag || items[1] == 7
				assert flag || items[0] == 4
				mut fixed := [false, true]!
				fixed[0] = fixed[1]
				assert fixed[0]
			}',
			'fn f() {
				mut a := []int{len: 4}
				defer {assert a[3] == 3}
				for i in 0 .. 4 { a[i] += i }
				assert a[2] == 2
			}',
			'fn f(input []int, i int)
				requires i >= 0 && i < input.len
			{
				mut items := input.clone()
				items[i] = 7
				snapshot := items.clone()
				items[i] = 3
				assert snapshot[i] == 7
				assert items[i] == 3
				assert items.len == input.len
			}',
			'fn f(flag bool) {
				mut text := "a"
				old := text
				if flag {text += "é"} else {text = text + "b"}
				assert old == "a"
				assert !flag || text == "aé"
				assert flag || text == "ab"
				assert !flag || text[2] == u8(169)
				assert text != ""
			}',
			'fn last(s string) u8
				requires s.len <= 100
				ensures result == 33
			{
				mut text := s
				text += "!"
				return text[s.len]
			}',
			'fn f() {
				mut a := [0]
				mut s := ""
				for a[0] < 3 {
					assert a[0] >= 0 && a[0] <= 3, "invariant"
					assert s.len == a[0], "invariant"
					s += "a"
					a[0] += 1
				}
				assert s.len == 3
			}',
		] {
			program := generate('proof.v', source, bits)!
			assert program.obligations.len > 0
			for goal in program.obligations {
				result := solver.check(goal)!
				assert result.status == .proved, '${goal.description}: ${result.detail}'
			}
		}
		bad := [
			'fn f(n int) int ensures result == 0 { return f(n) }',
			'fn pair(n int) (value int, positive bool)
				requires n >= 0
				ensures value == n
				ensures positive == (n > 0)
			{
				previous, flag := pair(n)
				return previous, flag
			}',
			'fn f(n int) { if n == 0 { f(n - 1) } }',
			'fn f(n u32) { if n < 20 { f(n + 1) } }',
			'fn f(n int) requires n > 0 { f(n - 1) }',
			'fn f() { mut a := [0]; a[1] = 1 }',
			'fn f() { mut a := [u8(255)]; a[0] += 1 }',
			'fn f() { mut a := [0]; a[0] = 9; assert a[0] == 0 }',
			'fn f() { mut s := "a"; s += "b"; assert s == "ac" }',
			'fn f() { mut s := "a"; s = ""; assert s[0] == u8(97) }',
			'fn f() { mut a := []int{}; for a.len < 2 { assert a.len <= 2, "invariant"; a << 0 }; assert a.len == 0 }',
		]
		for source in bad {
			program := generate('counterexample.v', source, bits)!
			mut failed := false
			for goal in program.obligations {
				if solver.check(goal)!.status == .disproved { failed = true }
			}
			assert failed, source
		}
	}
}

fn test_array_initializers_with_lengths_and_init_values() ! {
	program := generate_partial('initializers.v', 'fn f(n int) {
	if n < 0 || n > 1000 {
		return
	}
	mut a := []int{len: 65}
	a[0] = 2
	assert a[64] == 0
	b := []int{len: 2, init: 4}
	assert b[1] == 4
	c := []u8{len: n, cap: n + 1}
	assert c.len == n
	d := [3]i16{init: -1}
	assert d[2] == -1
}
fn negative(n int) []int {
	return []int{len: n}
}
', 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.obligations.any(it.function_name == 'negative'
		&& it.description.contains('not negative'))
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
	for goal in program.obligations {
		expected := if goal.function_name == 'negative' { Status.disproved } else { Status.proved }
		assert check(goal, config)!.status == expected, goal.description
	}
}
