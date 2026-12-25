module verify

import os

// Loops beyond the expansion budget, which are checked for one arbitrary
// iteration that starts in any state the loop can reach.

fn arbitrary_config() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return none
	}
	return SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 10000
	}
}

const arbitrary_types = 'struct Rec {
mut:
	n    int
	xs   []int
	name string
	part Part
}
struct Part { k int }
fn C.poke(voidptr)
fn found(xs []int) ?int {
	for i in 0 .. xs.len {
		for x in xs { if x == i { return 5 } }
	}
	return none
}
fn set(mut r Rec) { r.n = 50 }
'

// verify_claims checks the assertions of `check`: those with the word `true`

fn verify_claims(body string, config SolverConfig) ! {
	source := arbitrary_types + body
	lines := source.split_into_lines()
	program := generate_partial('loops.v', source, 64)!
	assert program.skipped.all(it.function_name != 'check'), program.skipped.str()
	mut claims := map[int]bool{}
	for goal in program.obligations.filter(it.function_name == 'check'
		&& it.description.starts_with('assertion')) {
		proved := check(goal, config)!.status == .proved
		claims[goal.line] = proved && (claims[goal.line] or { true })
	}
	assert claims.len > 0
	for line, proved in claims {
		text := lines[line - 1]
		assert text.contains('// holds') || text.contains('// fails'), text
		assert proved == text.contains('// holds'), text
	}
}

fn test_nested_loops_check_every_iteration() ! {
	config := arbitrary_config() or { return }
	verify_claims('fn check(n int) int {
	k := 7
	mut s := 0
	mut z := 0
	mut last := -1
	for i := 0; i < n; i++ {
		for j in i .. n {
			assert i >= 0 && j >= i && j < n // holds
			assert j < 5 // fails
			last = j
			s = 1
			z++
		}
	}
	assert k == 7 // holds
	assert z >= 0 // holds
	assert z == 0 // fails
	assert s == 0 // fails
	assert last == -1 // fails
	return s
}',
		config)!
}

fn test_changes_reach_the_head_through_other_locals() ! {
	config := arbitrary_config() or { return }
	verify_claims('fn check(n int) int {
	mut a, mut b, mut c, mut d := 0, 0, 0, 0
	for _ in 0 .. 100 {
		assert b == 0 // fails
		d = c
		c = b
		b = a
		a = 1
	}
	assert a == 0 || a == 1 // fails
	assert d == 0 // fails
	return d
}',
		config)!
}

fn test_jumps_and_returns_leave_with_their_own_state() ! {
	config := arbitrary_config() or { return }
	verify_claims('fn check(xs []int, n int) int {
	mut r := 0
	mut i := 0
	for {
		for x in xs {
			if x == 9 { return 3 }
			if x == 8 { continue }
			r = x
			if x == 7 { break }
			assert x != 7 && x != 8 && x != 9 // holds
		}
		i++
		if i > n {
			r = 77
			break
		}
	}
	assert r == 77 // holds
	assert i > n // holds
	assert i == 1 // fails
	return r
}',
		config)!
}

fn test_structs_arrays_and_strings_change_in_part() ! {
	config := arbitrary_config() or { return }
	verify_claims("fn check(n int) int {
	base := [1, 2, 3]
	mut a := base.clone()
	mut c := base.clone()
	mut grown := []int{}
	mut text := 'a'
	mut r := Rec{ n: 1, name: 'ab' }
	q := r
	for i in 0 .. n {
		for j in 0 .. 3 {
			a[j] = 9
			c[j] = 8
			grown << j
			text = text + 'b'
			r.part = Part{ k: 4 }
			r.n = 2
		}
	}
	assert a.len == 3 && base[0] == 1 // holds
	assert a[0] == 1 // fails
	assert a[0] == c[0] // fails
	assert grown.len == 0 // fails
	assert text.len == 1 // fails
	assert r.name.len == 2 && q.n == 1 // holds
	assert r.n == 1 // fails
	assert r.part.k == 0 // fails
	return a[0]
}",
		config)!
}

fn test_effects_of_later_iterations_reach_earlier_statements() ! {
	config := arbitrary_config() or { return }
	// The address escapes after the assertion, in the previous iteration.
	verify_claims('fn check(n int) int {
	mut x := 5
	for _ in 0 .. 70 {
		x = 5
		C.poke(unsafe { nil })
		assert x == 5 // fails
		unsafe { C.poke(&x) }
	}
	mut r := Rec{ n: 1 }
	for _ in 0 .. n { set(mut r) }
	assert r.n == 1 // fails
	return x
}',
		config)!
	verify_claims('fn check(n int) int {
	mut x := 1
	p := &x
	for _ in 0 .. 70 { x = 2 }
	assert *p == 1 // fails
	return *p
}',
		config)!
}

fn test_a_counter_that_can_go_down_has_no_lower_bound() ! {
	config := arbitrary_config() or { return }
	verify_claims('fn check(n int) int {
	mut down := 0
	mut reset := 0
	mut negative := 0
	mut up := 0
	for i in 0 .. n {
		for j in 0 .. n {
			down--
			reset++
			if j > 3 { reset = -5 }
			negative += -3
			up += 2
		}
	}
	assert up >= 0 // holds
	assert down >= 0 // fails
	assert reset >= 0 // fails
	assert negative >= 0 // fails
	return up
}',
		config)!
	// The guess itself is a goal of every iteration.
	program := generate('counter.v', 'fn check() {
	mut k := i8(100)
	for _ in 0 .. 70 { k++ }
}', 64)!
	guess := program.obligations.filter(it.description.contains('at or above its first value'))
	assert guess.len == 1
	assert check(guess[0], config)!.status == .disproved
}

fn test_called_functions_keep_their_results() ! {
	config := arbitrary_config() or { return }
	verify_claims('fn check(xs []int, n int) int {
	mut r := 0
	for i in 0 .. n {
		for j in 0 .. n {
			r = found(xs) or { continue }
		}
	}
	assert r == 0 // fails
	return r
}',
		config)!
	verify_claims('fn check(xs []int) int {
	v := found(xs) or { 0 }
	assert v == 5 // fails
	return v
}',
		config)!
}

fn test_changed_maps_are_checked_without_a_model() ! {
	program := generate_partial('skipped.v', "fn maps(n int) {
	mut m := map[string]int{}
	for i in 0 .. n { for j in 0 .. n { m['a'] = j } }
}
fn value(n int) int {
	return if n > 0 {
		mut k := 0
		for i in 0 .. n { for j in 0 .. n { k = j } }
		k
	} else { 0 }
}", 64)!
	assert program.functions == 2, program.skipped.str()
	assert program.skipped.len == 0
	jumps := generate_partial('jumps.v', 'fn jumps(n int) {
	mut k := 0
	for i in 0 .. n { again: for j in 0 .. n { k = j; unsafe { goto again } } }
}', 64)!
	assert jumps.skipped.map(it.function_name) == ['jumps']
	assert jumps.obligations.len == 0
}
