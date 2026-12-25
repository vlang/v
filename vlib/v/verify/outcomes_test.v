module verify

import os

const lookup_source = 'fn maybe(x int) ?int {
	if x == 0 { return none }
	return x
}
fn required(x int) !int {
	if x == 0 { return error("zero") }
	return x
}
fn relay(x int) ?int {
	y := maybe(x)?
	assert y != 0
	return y
}
fn forward(x int) !int {
	y := required(x)!
	assert y != 0
	return y
}
fn check(x int) {
	a := relay(x) or { 0 }
	b := forward(x) or { 0 }
	assert a == x
	assert b == x
	if y := maybe(x) { assert y == x && x != 0 } else { assert x == 0 }
	if z := required(x) { assert z == x && x != 0 } else { assert x == 0 }
}'

fn test_expanded_fallible_calls_and_skipped_handlers() ! {
	for bits in [32, 64] {
		program := generate_partial('fallible.v', lookup_source, bits)!
		assert program.functions == 5, program.skipped.str()
		last := program.obligations.last()
		assert last.function_name == 'check'
		// The bodies are expanded, so no goal here relies on the proof of another function.
		assert last.dependencies.len == 0
	}
	for source in [
		'fn f() !int { return error("bad".clone()) }',
		'fn f() !int { return error_with_code("no", 1) }',
		'fn f() ?int { return error("no") }',
	] {
		// The caller knows that the call fails.
		caller := '\nfn caller() { mut x := 1; x = f() or { 7 }; assert x == 7 }'
		program := generate_partial('errors.v', source + caller, 64)!
		assert program.skipped.len == 0, source
		assert program.obligations.len == 1, source
	}
	for source in [
		'fn f() !int { return none }',
		'fn f() { mut a := {1:2}; b := a; a[1] = 3; assert b[1] == 2 }',
		'fn f() { mut m := map[int]int{}; for m.len < 2 { assert m.len <= 2, "invariant"; m[1] = 3 } }',
	] {
		program := generate_partial('unsupported.v', source, 64)!
		assert program.skipped.len == 1, source
		assert program.obligations.len == 0, source
	}
	// A map outside the model is unknown, but its function is checked.
	for source in [
		'fn f(key string) { a := {"x":1}; assert a[key] == 0 }',
		'fn f() { mut m := {1:1}; for i in 0 .. 64 { m[i] = i }; assert m[2] == 2 }',
	] {
		program := generate_partial('unmodeled.v', source, 64)!
		assert program.skipped.len == 0, source
		assert program.obligations.any(it.description.contains('assert')), source
	}
	bad := generate_partial('unsupported.v', 'fn fail() !int { return error("bad") }
		fn f() { assert true; x := fail() or { a := {1:2}; b := a; b[1] }; assert x == 0 }
		fn caller() { f() }', 64)!
	// `caller` makes an abstract call to the skipped `f`.
	assert bad.skipped.len == 1
	assert bad.skipped[0].function_name == 'f'
	assert bad.obligations.len == 0
}

fn test_maps_and_fallible_calls_with_solver() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	path := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		eprintln('Skipping map and fallible call tests with ${kind}')
		return
	}
	mut solver := new_solver(SolverConfig{ kind: kind, executable: path, timeout_ms: 5000 })!
	for bits in [32, 64] {
		for source in [
			lookup_source,
			'fn f(x int, flag bool) {
				mut table := {1: 2}
				table[x] = 0
				assert x in table
				assert table[x] == 0
				assert x != 1 || table.len == 1
				assert x == 1 || table.len == 2
				if flag { table[1] = 7 } else { table[2] = 9 }
				assert !flag || table[1] == 7
				assert flag || table[2] == 9
				assert flag || x == 1 || x == 2 || table.len == 3
			}',
			'fn f() {
				mut m := map[string]bool{}
				m["v"] = false
				assert "v" in m && "other" !in m
				a := m["v"] or { true }
				b := m["other"] or { true }
				assert !a && b
				assert !m["other"]
			}',
			'fn f(x int) {
				mut m := map[int]int{}
				for i in 0 .. 4 { m[i] = i }
				assert m.len == 4
				if y := m[x] { assert x == y } else { assert x < 0 || x >= 4 }
			}',
			'fn ok() ?bool { return false }
			fn f(z int) { x := ok() or { 1 / z == 0 }; assert !x }',
			'fn maybe(x int) ?int { if x == 0 { return none }; return x }
			fn f(x int) int ensures result == x {
				v := maybe(x) or { return 0 }
				return v
			}',
		] {
			program := generate('good.v', source, bits)!
			assert program.obligations.len > 0
			for goal in program.obligations {
				result := solver.check(goal)!
				assert result.status == .proved, '${goal.description}: ${result.detail}'
			}
		}
		for source in [
			'fn f() { m := {1:0}; assert 2 in m }',
			'fn f(x int) { mut m := {1:2}; m[x] = 3; assert m[1] == 2 }',
			'fn f(flag bool) { mut m := map[int]int{}; if flag { m[2] = 1 }; assert m.len == 1 }',
			'fn f() ?int { return none }
			fn g() { v := f() or { 1 }; assert v == 0 }',
			'fn f() !int { return error("bad") }
			fn g(z int) { v := f() or { 1 / z }; assert v == v }',
			'fn f() !int { return error("bad") }
			fn g() !int { defer { assert false }; return f()! }',
			'fn f() ?int { return none }
			fn g() ?int { return f()? }
			fn h() { x := g() or { 7 }; assert x == 0 }',
		] {
			program := generate('bad.v', source, bits)!
			mut failed := false
			for goal in program.obligations {
				if solver.check(goal)!.status == .disproved { failed = true }
			}
			assert failed, source
		}
	}
}
