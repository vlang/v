module verify

import os

fn unbounded_loop_statuses(source string, bits int) !map[string]Status {
	program := generate('unbounded.v', source, bits)!
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		eprintln('Skipping unbounded loop solver tests with ${kind}')
		return map[string]Status{}
	}
	config := SolverConfig{ kind: kind, executable: solver, timeout_ms: 20000 }
	mut statuses := map[string]Status{}
	for goal in program.obligations {
		status := check(goal, config)!.status
		key := '${goal.function_name}: ${goal.description}'
		// One description can have several goals: keep a failure.
		if statuses[key] or { Status.proved } == .proved { statuses[key] = status }
	}
	return statuses
}

fn expansion_goals(source string) ![]string {
	program := generate('unbounded.v', source, 64)!
	return program.obligations.map(it.description).filter(it.starts_with('symbolic loop expansion')
		|| it.starts_with('loop exits within'))
}

// An expansion that some input outruns is replaced by one arbitrary iteration.
fn test_loops_without_a_known_bound_are_not_expanded() ! {
	for source in [
		'fn f(n int) { for i in 0 .. n { assert i >= 0 } }',
		'fn f(n int) { for i in 0 .. n / 2 + 1 { assert i >= 0 } }',
		'fn f(a []int) { for x in a { assert x == x } }',
		'fn f(a []int, lo int, hi int) { for x in a[lo..hi] { assert x == x } }',
		'fn f(a []int) { mut i := 0 for i < a.len && a[i] == 3 { i++ } }',
		'fn f(n int) { for i := 0; i < n; i++ { if i == 7 { continue } } }',
		'fn f(n int) { for i := n; i >= 0; i-- { assert i <= n } }',
		'fn f(a []int, n int) { if a.len > 3 && n == 4 { for x in a { if x == n { break } } } }',
		'fn f(n u8) { for i in 0 .. int(n) { assert i < 255 } }',
	] {
		assert expansion_goals(source)! == [], source
	}
}

// A known bound keeps the exact expansion.
fn test_loops_with_a_known_bound_are_expanded() ! {
	for source in [
		'fn f(n int) requires n <= 4 { for i in 0 .. n { assert i < 4 } }',
		'fn f(n int) { if n > 4 { return } for i in 0 .. n { assert i < 4 } }',
		'fn f(n int) { for i in 0 .. n % 5 { assert i < 4 } }',
		'fn f(n int) { for i in 0 .. n { if i == 3 { break } } }',
		'fn f(n int, m int) requires n <= m && m <= 4 { for i in 0 .. n { assert i < 4 } }',
		'fn f(n int) { for i in n - 3 .. n { assert i < n } }',
		'fn f(n int) requires n <= 4 { mut i := 0 for i < n { i++ } }',
		'fn f(n u8) { mut x := n for x > 0 { x /= 2 } }',
	] {
		assert expansion_goals(source)!.len == 1, source
	}
}

// Where nothing shows that a loop ends, the goal about its iterations still says so.
// It is about the bounded expansion or about the distance to the end, and it is not proved.
fn test_loops_that_may_not_end_keep_a_goal_that_says_so() ! {
	for source in [
		'fn f(n int) { mut i := 0 for i < n { assert i == 0 } }',
		'fn f(n int) { mut i := 0 for i < n { if i == 9 { continue } i++ } }',
		'fn f(n int) { mut i := 0 for i < n { i-- } }',
		'fn f(n int, by int) { mut i := 0 for i < n { i += by } }',
		'fn f(n int) { mut i := 0 mut m := n for i < m { i++ m++ } }',
		'fn f(mut a []int) { for i in 0 .. a.len { a << i } }',
		"fn f() { mut s := 'a' for _ in s { s += 'x' } }",
	] {
		assert end_goals(source)!.len == 1, source
		for goal, status in unbounded_loop_statuses(source, 64)! {
			if is_end_goal(goal.all_after(': ')) {
				assert status != .proved, source
			}
		}
	}
	// This one ends, and each iteration shows it.
	dividing := 'fn f(n int) { mut x := n for x > 0 { x /= 10 } }'
	assert end_goals(dividing)!.len == 1
	for goal, status in unbounded_loop_statuses(dividing, 64)! {
		if is_end_goal(goal.all_after(': ')) {
			assert status == .proved
		}
	}
}

fn is_end_goal(description string) bool {
	return description.starts_with('symbolic loop expansion')
		|| description.starts_with('loop exits within') || description.starts_with(closer_claim)
}

fn end_goals(source string) ![]string {
	return generate('unbounded.v', source, 64)!.obligations.map(it.description).filter(is_end_goal(it))
}

const counted = 'fn matching(a []int) int {
	mut n := 0
	for x in a {
		if x > 0 { n++ }
	}
	assert n >= 0
	assert n <= a.len
	return n
}
fn blanks(s string) int {
	mut i := 0
	mut n := 0
	for i < s.len {
		if s[i] == ` ` { n += 1 }
		i++
	}
	assert n <= i
	return n
}
fn last(a []int, x int) int {
	mut i := a.len - 1
	for i >= 0 && a[i] != x { i-- }
	assert i < a.len
	return i
}'

fn test_counters_of_unbounded_loops() ! {
	for bits in [32, 64] {
		for goal, status in unbounded_loop_statuses(counted, bits)! {
			assert status == .proved, '${bits} ${goal}'
		}
	}
}

// One arbitrary iteration must not prove what only some executions satisfy.
fn test_unbounded_loops_do_not_prove_false_claims() ! {
	source := 'fn twice(a []int) {
	mut n := 0
	for x in a {
		if x > 0 { n++ }
		n++
	}
	assert n <= a.len, "twice"
}
fn nested(a []int) {
	mut n := 0
	for x in a {
		for _ in 0 .. 3 { if x > 0 { n++ } }
	}
	assert n <= a.len, "nested"
}
fn none_left(a []int) {
	mut n := 0
	for _ in a { n++ }
	assert n == 0, "none"
}
fn skipping(n int) {
	mut c := 0
	for i := 0; i < n; i += 2 { c++ }
	assert c == n, "skipping"
}
fn falling(n int) {
	mut i := n
	for i > 0 { i-- }
	assert i == n, "falling"
}'
	statuses := unbounded_loop_statuses(source, 64)!
	if statuses.len == 0 { return }
	for name in ['twice', 'nested', 'none', 'skipping', 'falling'] {
		found := statuses.keys().filter(it.contains('assertion') && it.contains('"${name}"'))
		assert found.len == 1, name
		assert statuses[found[0]] == .disproved, name
	}
}

// The index of the first loop is equal to the bound that later loops have too.
fn test_later_loops_without_a_known_bound_are_not_expanded() ! {
	for source in [
		'fn f(a []int, b []int) int { mut n := 0
			for x in a { if x == 3 { n = 1 } }
			for x in b { if x == 3 { n = 2 } }
			for x in a { if x == 4 { n = 3 } }
			return n }',
		'fn f(a []int, b []int) int { mut n := 0
			for x in a { if x == 3 { n = 1 } }
			for x in a { if b.any(it == x) || a.any(it > x) || b.any(it < x) { n = 2 } }
			return n }',
	] {
		assert expansion_goals(source)! == [], source
	}
}

// Every step of an expansion runs the loops of `any` again. The bound is known here, but
// the passes for one function do not suffice for 40 steps.
fn test_an_expansion_without_enough_passes_is_replaced() ! {
	source := 'struct Seen { mut: last int }
fn (mut s Seen) add(x int) bool { s.last = x return x == 3 }
fn f(a []int, b []int, n int, mut seen Seen) int {
	mut found := 0
	if n > 40 { return 0 }
	for i in 0 .. n {
		assert i < 40
		if a.any(seen.add(it)) || b.any(seen.add(it)) || a.any(seen.add(-1)) || b.any(seen.add(-1)) {
			found = 1
		}
	}
	return found
}'
	assert expansion_goals(source)! == []
	statuses := unbounded_loop_statuses(source, 64)!
	for goal, status in statuses {
		assert status == .proved, goal
	}
}

fn test_loop_after_a_read_from_a_large_string_table() ! {
	table := 'a' + 'b'.repeat(4095)
	for byte, goals in {
		97: 0
		98: 1
	} {
		source := 'fn f(n int) {
			text := "${table}"
			if text[0] == u8(${byte}) {
				mut i := 0
				for i + 1 < n { i++ }
			}
		}'
		assert expansion_goals(source)!.len == goals
	}
}

fn test_witness_arithmetic() {
	small := Word{ width: 8, low: 200 }
	assert small.is_negative()
	assert small.negated().low == 56
	assert small.add(Word{ width: 8, low: 100 }).low == 44
	assert small.extended(16, true).low == 0xffc8
	assert small.extended(16, false).low == 200
	assert small.below(Word{ width: 8, low: 1 }, true)
	assert !small.below(Word{ width: 8, low: 1 }, false)
	wide := Word{ width: 64, low: u64(1) << 63 }.extended(65, true)
	assert wide.high == 1 && wide.is_negative()
	assert wide.negated().high == 0
	assert split_terms('and (bvslt a (_ bv1 8)) b') == ['and', '(bvslt a (_ bv1 8))', 'b']
}

fn test_witness_search_finds_only_satisfying_values() {
	definitions := ['(declare-fun n () (_ BitVec 64))',
		'(declare-fun a () (Array (_ BitVec 64) (_ BitVec 8)))',
		'(define-fun half () (_ BitVec 64) (bvlshr n (_ bv1 64)))']
	for condition in ['(bvsgt half (_ bv64 64))',
		'(bvsgt ((_ extract 31 0) (bvsub n (_ bv1 64))) (_ bv64 32))', '(= (select a n) (_ bv7 8))',
		'(and (bvslt n (_ bv9 64)) (not (bvslt n (_ bv8 64))))', '(or (bvslt n n) (= half (_ bv3 64)))'] {
		assert has_witness(definitions, condition), condition
	}
	for condition in ['false', '(bvslt n n)',
		'(and (= n (_ bv1 64)) (bvsgt ((_ extract 31 0) n) (_ bv64 32)))',
		'(and (bvslt n (_ bv9 64)) (bvsgt n (_ bv9 64)))',
		'(and (= (select a n) (_ bv7 8)) (= (select a n) (_ bv8 8)))',
		'(= (bvurem n (_ bv5 64)) (_ bv6 64))'] {
		assert !has_witness(definitions, condition), condition
	}
}
