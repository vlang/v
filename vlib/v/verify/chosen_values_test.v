module verify

import os

// Values chosen by `if`, `match` and `or`, option variables, and unmodeled
// values used where a string, an array, a struct or a number is expected.

fn chosen_config() ?SolverConfig {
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

// chosen_statuses checks the assertions of `check` in source order.
fn chosen_statuses(source string, config SolverConfig) ![]Status {
	program := generate_partial('raw.v', source, 64)!
	assert program.skipped.all(it.function_name != 'check'), program.skipped.str()
	mut statuses := []Status{}
	for goal in program.obligations.filter(it.function_name == 'check'
		&& it.description.starts_with('assertion')) {
		statuses << check(goal, config)!.status
	}
	return statuses
}

const chosen_types = 'struct State {
	n int
	s string
}
struct Config {
	limit ?int
	name  ?string
	state &State = unsafe { nil }
}
enum Color {
	red
	green
}
fn C.poke(voidptr)
'

fn test_option_variables_have_unknown_values() ! {
	config := chosen_config() or { return }
	assert chosen_statuses(chosen_types + 'fn check(c Config) int {
	a := c.limit or { 5 }
	mut seen := 0
	if n := c.name {
		seen = 1
		assert n.len >= 0
	} else {
		seen = 2
	}
	assert seen == 1 || seen == 2
	assert seen == 1
	assert a == 5
	return a
}',
		config)! == [Status.proved, .proved, .disproved, .disproved]
}

fn test_effects_inside_chosen_values() ! {
	config := chosen_config() or { return }
	assert chosen_statuses(chosen_types + 'fn check(c bool) {
	mut a := [1, 2]
	x := if c {
		C.poke(a.data)
		1
	} else {
		2
	}
	assert x == 1 || x == 2
	assert !c || x == 1
	assert c || a[0] == 1
	assert a[0] == 1
}',
		config)! == [Status.proved, .proved, .proved, .disproved]
}

fn test_match_values_of_every_type() ! {
	config := chosen_config() or { return }
	assert chosen_statuses(chosen_types + "fn check(c Color, n int, x f64) {
	// A cast can give a value outside the members.
	w := match c {
		.red { 1 }
		.green { 2 }
	}
	assert w == 1 || w == 2
	s := match n {
		1 { 'one' }
		2 { 'two' }
		else { 'many' }
	}
	assert s.len == 3 || s.len == 4
	assert s.len == 3
	y := match n {
		1 { 2.5 }
		else { 1 }
	}
	assert y >= 1.0
	assert y == 1.0
	z := match n {
		1 { State{n: 1} }
		else { State{n: 2} }
	}
	assert z.n == 1 || z.n == 2
	assert z.n == 1
}",
		config)! == [Status.disproved, .proved, .disproved, .proved, .disproved, .proved, .disproved]
}

fn test_numbers_of_an_unknown_type_can_overflow() ! {
	config := chosen_config() or { return }
	program := generate_partial('chosen.v', 'fn next() int {
	x := C.errno + 1
	return int(x)
}
fn half(n int) int {
	x := C.errno / 2
	return int(x)
}
fn divide(n int) int {
	x := n / C.errno
	return int(x)
}
',
		64)!
	assert program.skipped.len == 0, program.skipped.str()
	mut next := []Status{}
	for goal in program.obligations.filter(it.function_name == 'next') {
		next << check(goal, config)!.status
	}
	assert next == [Status.disproved]
	for goal in program.obligations.filter(it.function_name == 'half') {
		assert check(goal, config)!.status == .proved, goal.description
	}
	divisor := program.obligations.filter(it.function_name == 'divide'
		&& it.description.contains('nonzero'))
	assert divisor.len == 1
	assert check(divisor[0], config)!.status == .disproved
}

fn test_unmodeled_values_take_the_type_of_their_destination() ! {
	config := chosen_config() or { return }
	assert chosen_statuses(chosen_types + 'fn width(s string, a []int, p State) int { return s.len }
fn load() []int { return [] }
fn named(_ int, _ string) int { return 1 }
fn total(xs ...string) int { return xs.len }
fn spread(xs []string) int { return total(...xs) }
fn check(c Config) {
	k := 3
	n := width("abc", [], *c.state)
	assert k == 3
	a := load()
	assert a.len >= 0
	assert a.len == 1
	assert n == 1
}',
		config)! == [Status.proved, .proved, .disproved, .disproved]
}
