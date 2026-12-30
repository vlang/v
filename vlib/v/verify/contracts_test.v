module verify

import os

fn contract_solver() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	executable := os.getenv(if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' })
	if executable != '' { return SolverConfig{ kind: kind, executable: executable } }
	path := os.find_abs_path_of_executable(kind.str()) or {
		eprintln('Skipping contract solver tests: install ${kind} or set its executable')
		return none
	}
	return SolverConfig{ kind: kind, executable: path }
}

fn solve_contract_program(source string, bits int, config SolverConfig) ![]CheckResult {
	program := generate('contracts.v', source, bits)!
	mut results := []CheckResult{}
	for obligation in program.obligations { results << check(obligation, config)! }
	return results
}

fn test_contracts_verify_maximum_and_reject_wrong_implementation() ! {
	config := contract_solver() or { return }
	correct := 'fn maximum(a u32, b u32) u32
		ensures result >= a
		ensures result >= b
		ensures result == a || result == b
		{ return if a > b { a } else { b } }'
	results := solve_contract_program(correct, 64, config)!
	assert results.len == 3
	assert results.all(it.status == .proved)
	wrong := correct.replace('return if a > b { a } else { b }', 'return a')
	failures := solve_contract_program(wrong, 64, config)!
	assert failures.any(it.status == .disproved && it.obligation.description.contains('postcondition'))
	assert failures.filter(it.status == .disproved)[0].detail.contains('b =')
}

fn test_postconditions_cover_each_early_return_and_if_expression_branch() ! {
	config := contract_solver() or { return }
	results := solve_contract_program('fn maximum(a int, b int) int
		ensures result >= a
		ensures result >= b
		{ if a >= b { return a }; return b }
		fn nested(a int, b int, flag bool) int
		ensures result == a || result == b
		{ return if flag { if a > b { a } else { b } } else { b } }', 64, config)!
	assert results.len == 5
	assert results.all(it.status == .proved)
}

fn test_calls_use_verified_summaries_in_dependency_order() ! {
	config := contract_solver() or { return }
	source := 'fn client(value u32) u32
		requires value < u32(4294967295)
		ensures result > value
		{ return increment(value) }
		fn increment(value u32) u32
		requires value < u32(4294967295)
		ensures result == value + 1
		{ return value + 1 }'
	program := generate('calls.v', source, 64)!
	assert program.functions == 2
	assert program.obligations[0].function_name == 'increment'
	client := program.obligations.filter(it.function_name == 'client')
	assert client.len > 0
	assert client.filter(it.kind == .proof).all('increment' in it.dependencies)
	assert client.any(it.inputs.any(it.name.starts_with('result of increment')))
	for obligation in program.obligations {
		assert check(obligation, config)!.status == .proved
	}
}

fn test_calls_prove_preconditions_and_do_not_trust_bad_callee_bodies() ! {
	config := contract_solver() or { return }
	precondition := 'fn nonnegative(value int) int
		requires value >= 0
		ensures result >= 0
		{ return value }
		fn caller(value int) int { return nonnegative(value) }'
	results := solve_contract_program(precondition, 64, config)!
	assert results.any(it.status == .disproved && it.obligation.description.contains('precondition'))
	bad_summary := 'fn caller(a u32, b u32) u32
		ensures result >= b
		{ return broken(a, b) }
		fn broken(a u32, b u32) u32
		ensures result >= b
		{ return a }'
	program := generate('bad_summary.v', bad_summary, 64)!
	assert program.obligations[0].function_name == 'broken'
	assert check(program.obligations[0], config)!.status == .disproved
	caller := program.obligations.filter(it.function_name == 'caller')
	assert caller.len == 1
	assert caller[0].dependencies == ['broken']
	// A runner must block this conditional result when `broken` fails. The
	// independent query deliberately carries that explicit dependency.
	assert check(caller[0], config)!.status == .proved
}

fn test_calls_without_ensures_have_unconstrained_results() ! {
	config := contract_solver() or { return }
	program := generate('opaque.v', 'fn identity(value int) int { return value }
		fn caller(value int) { assert identity(value) == value }', 64)!
	assert program.obligations.len == 1
	result := check(program.obligations[0], config)!
	assert result.status == .disproved
	assert result.detail.contains('result of identity')
}

fn test_rejects_unmeasured_recursion_external_calls_and_impure_contracts() {
	cases := [
		'fn f(value bool) bool { return f(value) }',
		'fn f(value int) int { return g(value) }\nfn g(value int) int { return f(value) }',
		'fn f() { println(1) }',
		'fn f(value int) int ensures missing > 0 { return value }',
		'fn f(result int) int ensures result > 0 { return result }',
		'fn f(value int) int ensures helper(value) { return value }\nfn helper(value int) bool {return true}',
	]
	for source in cases {
		if _ := generate('rejected_contract.v', source, 64) {
			assert false, source
		}
	}
}

fn test_arithmetic_safety_without_assertions_or_contracts() ! {
	config := contract_solver() or { return }
	for bits in [32, 64] {
		maximum := if bits == 32 { '2147483647' } else { '9223372036854775807' }
		results := solve_contract_program('fn addition(a int, b int) int { return a + b }
			fn subtraction(a int, b int) int { return a - b }
			fn multiplication(a int, b int) int
			requires a == ${maximum}
			requires b == 2
			{ return a * b }
			fn negation(value int) int { return -value }', bits, config)!
		assert results.len == 5
		assert results.filter(it.obligation.kind == .proof).all(it.status == .disproved), '${results}'
		assert results.filter(it.obligation.kind == .precondition_satisfiable).all(it.status == .proved)
	}
	unsigned := solve_contract_program('fn add(a u32, b u32) u32 { return a + b }
		fn sub(a u32, b u32) u32 { return a - b }
		fn mul(a u32, b u32) u32 { return a * b }', 64, config)!
	assert unsigned.len == 3
	assert unsigned.all(it.status == .disproved)
	identity := generate('identity.v', 'fn identity(value int) int { return value }', 64)!
	assert identity.functions == 1
	assert identity.obligations.len == 0
}

fn test_requires_bound_arithmetic_without_changing_wrapping_semantics() ! {
	config := contract_solver() or { return }
	bounded := solve_contract_program('fn add(a int, b int) int
		requires a >= -100 && a <= 100
		requires b >= -100 && b <= 100
		ensures result == a + b
		{ return a + b }
		fn product(a u32, b u32) u32
		requires a <= 15 && b <= 15
		ensures result == a * b
		{ return a * b }', 64, config)!
	assert bounded.len > 4
	assert bounded.all(it.status == .proved)
	wrapping := solve_contract_program('fn f(value int) { assert value + 1 > value }', 64, config)!
	assert wrapping.len == 2
	assert wrapping.all(it.status == .disproved)
}

fn test_division_and_remainder_prove_zero_and_signed_overflow_safety() ! {
	config := contract_solver() or { return }
	unsafe_results := solve_contract_program('fn divide(a int, b int) int { return a / b }
		fn remainder(a int, b int) int { return a % b }', 64, config)!
	assert unsafe_results.len == 4
	assert unsafe_results.all(it.status == .disproved)
	safe_results := solve_contract_program('fn divide(a int, b int) int
		requires a >= 0
		requires b > 0
		ensures result >= 0
		{ return a / b }
		fn remainder(a u32, b u32) u32
		requires a <= 255
		requires b > 0
		requires b <= 15
		ensures result < b
		{ return a % b }', 64, config)!
	assert safe_results.all(it.status == .proved), '${safe_results}'
}

fn test_short_circuit_and_branch_guards_protect_partial_operations() ! {
	config := contract_solver() or { return }
	source := 'fn disjunction(value int) bool { return value == 0 || 100 / value > 0 }
		fn conjunction(value int) bool { return value != 0 && 100 / value > 0 }
		fn branch(value int) int { return if value == 0 { 0 } else { 100 / value } }
		fn increment(value u32) bool
		ensures result
		{ return value == u32(4294967295) || value + 1 > value }'
	results := solve_contract_program(source, 64, config)!
	assert results.len > 5
	assert results.all(it.status == .proved)
	bad := solve_contract_program('fn f(value int) bool { return value == 0 && 100 / value > 0 }',
		64, config)!
	assert bad.any(it.status == .disproved && it.obligation.description.contains('nonzero'))
}

fn test_contract_expressions_are_checked_before_becoming_assumptions() ! {
	config := contract_solver() or { return }
	unsafe_condition := solve_contract_program('fn f(value int) int
		requires 100 / value > 0
		{ return value }', 64, config)!
	assert unsafe_condition.any(it.status == .disproved && it.obligation.description.contains('nonzero'))
	guarded := solve_contract_program('fn f(value int) int
		requires value != 0 && 100 / value > 0
		{ return value }', 64, config)!
	assert guarded.all(it.status == .proved)
}

fn test_unsigned_comparisons_typed_literals_and_cast_safety() ! {
	config := contract_solver() or { return }
	unsigned := solve_contract_program('fn f() {
		assert u32(2147483648) > u32(1)
		assert u32(0xffffffff) > u32(1)
	}
	fn narrow(value int) u32
	requires value >= 0
	requires value <= int(4294967295)
	{ return u32(value) }
	fn widen(value u32) int { return int(value) }', 64, config)!
	assert unsigned.all(it.status == .proved)
	narrow := solve_contract_program('fn narrow(value int) u32 { return u32(value) }', 64, config)!
	assert narrow.len == 1
	assert narrow[0].status == .disproved
	cast32 := solve_contract_program('fn narrow(value u32) int { return int(value) }', 32, config)!
	assert cast32.len == 1
	assert cast32[0].status == .disproved
}

fn test_transitive_dependencies_are_preserved_through_safe_identity_calls() ! {
	program := generate('transitive.v', 'fn top(value int) int
		ensures result == value
		{ return middle(value) }
		fn middle(value int) int { return leaf(value) }
		fn leaf(value int) int ensures result == value { return value }', 64)!
	top := program.obligations.filter(it.function_name == 'top')
	assert top.len == 1
	// `middle` promises nothing, and its body may still use the contract of `leaf`.
	assert 'middle' !in top[0].dependencies
	assert 'leaf' in top[0].dependencies
}

fn test_dependencies_name_only_callees_that_supply_facts() ! {
	source := 'struct Box { mut: a int b int }
		fn plain(x int) int { return x / x }
		fn promised(x int) int requires x > 0 ensures result == 1 { return x / x }
		fn outer(x int) int { return if x > 0 { promised(x) } else { plain(x) } }
		fn (mut b Box) set(x int) modifies b.a { b.a = x }
		fn f(x int) { mut b := Box{} b.set(x) assert outer(x) + plain(x) > 0 }'
	program := generate('facts.v', source, 64)!
	goals := program.obligations.filter(it.function_name == 'f')
	assert goals.len > 0
	for goal in goals {
		mut names := goal.dependencies.clone()
		names.sort()
		assert names == ['Box.set', 'promised']
	}
	// A declared range can carry a fact through any function.
	checked := generate_partial('checked.v', source + '\ntype Percent = int in 0 .. 101', 64)!
	checked_goals := checked.obligations.filter(it.function_name == 'f')
	assert checked_goals.len == goals.len
	for goal in checked_goals {
		mut names := goal.dependencies.clone()
		names.sort()
		assert names == ['Box.set', 'outer', 'plain', 'promised']
	}
}

fn test_void_postconditions_and_explicit_cast_machine_values() ! {
	config := contract_solver() or { return }
	void_results := solve_contract_program('fn guarded(value int)
		requires value >= 0
		ensures value >= 0
		{ if value == 0 { return } }', 64, config)!
	assert void_results.len == 3
	assert void_results.all(it.status == .proved)
	assert void_results.any(it.obligation.description.contains('fallthrough'))
	casts := solve_contract_program('fn f() {
		negative := int(-0xffffffff)
		assert negative == int(-4294967295)
		minimum := int(-9223372036854775808)
		assert minimum < 0
		wrapped := u32(-1)
		assert wrapped == ~u32(0)
	}', 64, config)!
	assert casts.filter(it.obligation.description.starts_with('assertion:')).all(it.status == .proved)
	assert casts.filter(it.status == .disproved).len == 1
	assert casts.filter(it.status == .disproved)[0].obligation.description.contains('cast to u32')
}

fn test_named_returns_verify_each_slot_and_destructured_call() ! {
	source := 'fn minmax(a u32, b u32) (lo u32, hi u32)
	ensures lo <= hi
	ensures (lo == a && hi == b) || (lo == b && hi == a)
	{ if a > b { return b, a }; return a, b }
	fn caller(a u32, b u32) {
		lo, hi := minmax(a, b)
		assert lo <= hi
	}'
	program := generate('named_returns.v', source, 64)!
	assert program.functions == 2
	assert program.obligations.len == 5
	assert program.obligations.last().dependencies == ['minmax']
	config := contract_solver() or { return }
	for obligation in program.obligations {
		assert check(obligation, config)!.status == .proved
	}
	wrong := source.replace('return b, a', 'return a, b')
	results := solve_contract_program(wrong, 64, config)!
	assert results.any(it.status == .disproved && it.obligation.function_name == 'minmax')
}

fn test_named_returns_check_each_branch_and_forward_the_slots() ! {
	config := contract_solver() or { return }
	source := 'fn ordered(a u32, b u32) (lo u32, hi u32)
		ensures lo <= hi
		{ return if a > b { b, a } else { a, b } }
	fn forward(a u32, b u32) (first u32, last u32)
		ensures first <= last
		{ return if a == b { a, b } else { ordered(a, b) } }
	fn classify(n int, enabled bool) (value int, positive bool)
		ensures positive == (value > 0)
	{
		return if enabled {
			match n {
				0 { n, false }
				else { n, n > 0 }
			}
		} else {
			_, _ := if n > 0 { 1, true } else { 0, false }
			0, false
		}
	}'
	for bits in [32, 64] {
		results := solve_contract_program(source, bits, config)!
		assert results.len == 7
		assert results.all(it.status == .proved)
		wrong := source.replace('0 { n, false }', '0 { n, true }')
		checked := solve_contract_program(wrong, bits, config)!
		assert checked.filter(it.status == .proved).len == 6
		failures := checked.filter(it.status == .disproved)
		assert failures.len == 1
		assert failures[0].obligation.function_name == 'classify'
		assert failures[0].detail.contains('n = 0')
	}
}

fn test_named_branch_results_are_captured_before_defers() ! {
	config := contract_solver() or { return }
	results := solve_contract_program('fn capture(a int) (value int, positive bool)
		ensures value == a
		ensures positive == (value > 0)
	{
		mut n := a
		defer {
			assert n != 0
			n = 0
		}
		return if n > 0 { n, true } else { n, false }
	}', 64, config)!
	assert results.len == 6
	assert results.filter(it.status == .proved).len == 5
	assert results.any(it.status == .disproved && it.obligation.description.contains('assert n != 0'))
}

fn test_named_match_checks_the_path_outside_the_enum() ! {
	config := contract_solver() or { return }
	source := 'enum Kind { first second }
	fn classify(k Kind) (n int, first bool)
		ensures first == (n == 1)
	{
		return match k {
			.first { 1, true }
			.second { 2, false }
		}
	}'
	for pattern in ['.second', 'else'] {
		program := generate_partial('enum_match.v', source.replace('.second', pattern), 64)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.functions == 1
		mut statuses := []Status{}
		for goal in program.obligations { statuses << check(goal, config)!.status }
		assert statuses.filter(it == .proved).len == 2
		if pattern == 'else' {
			assert statuses.len == 2
		} else {
			assert statuses.len == 3
			assert .disproved in statuses
		}
	}
}

fn test_named_returns_support_heterogeneous_scalar_slots() ! {
	source := 'fn sign(a int) (value int, positive bool)
	ensures value == a
	ensures positive == (a > 0)
	{ return a, a > 0 }'
	program := generate('mixed_returns.v', source, 64)!
	assert program.obligations.len == 2
	config := contract_solver() or { return }
	for obligation in program.obligations {
		assert check(obligation, config)!.status == .proved
	}
}

fn test_spec_predicates_prove_and_disprove_reused_conditions() ! {
	source := 'spec fn bounded(x u32) bool { return x < 100 }
	spec fn same(a u32, b u32) bool { return a == b }
	fn first(value u32) u32 requires bounded(value) ensures same(value, result) { return value }
	fn second(n u32) u32 requires bounded(n) ensures same(n, result) { return first(n) }'
	program := generate('spec.v', source, 64)!
	assert program.functions == 2
	assert program.obligations.filter(it.kind == .precondition_satisfiable).len == 2
	config := contract_solver() or { return }
	for obligation in program.obligations {
		assert check(obligation, config)!.status == .proved
	}
	wrong := source.replace('return value }', 'return value + 1 }')
	failures := solve_contract_program(wrong, 64, config)!
	assert failures.any(it.status == .disproved && it.obligation.description.contains('postcondition'))
}

fn test_inherited_contracts_generate_method_proofs_without_receiver_assumptions() ! {
	source := 'spec interface Stepper {
		step(x u32) u32 { requires x < 100 ensures result == x + 1 }
	}
	struct Counter implements Stepper {}
	fn (c Counter) step(value u32) u32 { return value + 1 }'
	program := generate_partial('trait.v', source, 64)!
	assert program.functions == 1, program.skipped.str()
	assert program.skipped.len == 0
	assert program.obligations.any(it.kind == .precondition_satisfiable)
	assert program.obligations.any(it.description.contains('postcondition'))
	config := contract_solver() or { return }
	for obligation in program.obligations {
		assert check(obligation, config)!.status == .proved
	}
	bad := generate_partial('trait.v', source.replace('return value + 1', 'return value'), 64)!
	mut disproved := false
	for obligation in bad.obligations {
		if check(obligation, config)!.status == .disproved { disproved = true }
	}
	assert disproved
}

fn test_range_subtype_assumption_and_cast_obligation() ! {
	config := contract_solver() or { return }
	for bits in [32, 64] {
		program := generate_partial('ranges.v', 'type Percent = int in 0..100
 fn use(p Percent) { assert p >= 0 && p <= 100 }
 fn convert(n int) Percent { return Percent(n) }', bits)!
		mut results := []CheckResult{}
		for obligation in program.obligations { results << check(obligation, config)! }
		assert results.any(it.status == .proved && it.obligation.description.contains('assertion'))
		assert results.any(it.status == .disproved && it.obligation.description.contains('Percent range'))
	}
}

fn test_range_array_guards_at_both_word_widths() ! {
	config := contract_solver() or { return }
	for bits in [32, 64] {
		program := generate_partial('ranges.v', 'type Offset = int in -2..2
fn read(xs []Offset, i int) {
	if i >= 0 && i < xs.len { assert xs[i] >= -2 && xs[i] <= 2 }
}
fn forward(xs []Offset) []Offset { return xs }
fn invalid() []Offset { return [0, -3] }
fn plain(xs []int) { if xs.len > 0 { assert xs[0] <= 2 } }
', bits)!
		mut results := []CheckResult{}
		for obligation in program.obligations {
			results << check(obligation, config)!
		}
		assert results.any(it.status == .proved && it.obligation.description.starts_with('assertion'))
		assert results.any(it.status == .disproved && it.obligation.description.starts_with('assertion'))
		assert results.any(it.status == .proved && it.obligation.description.starts_with('return elements'))
		assert results.any(it.status == .disproved && it.obligation.description.starts_with('return elements'))
	}
}
