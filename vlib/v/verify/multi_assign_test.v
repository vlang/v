module verify

import os

// Multiple assignment and implicit reference receivers of checked methods.

fn multi_config() ?SolverConfig {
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

fn multi_statuses(program Program, name string, config SolverConfig) ![]Status {
	mut result := []Status{}
	for goal in program.obligations.filter(it.function_name == name
		&& it.description.starts_with('assertion')) {
		result << check(goal, config)!.status
	}
	return result
}

fn test_multiple_assignment_evaluates_values_first() ! {
	config := multi_config() or { return }
	program := generate_partial('multi.v', 'fn split(x int) (int, int) {
	return x, 0
}
fn swap(a int, b int) {
	mut x, mut y := a, b
	x, y = y, x
	assert x == b && y == a
}
fn shift(a int, b int, c int) {
	mut x, mut y, mut z := a, b, c
	x, y, z = y, z, x
	assert x == b && y == c && z == a
}
fn halves(n int) {
	mut q := 1
	mut r := 1
	k := n
	q, r = split(n)
	assert k == n
}
', 64)!
	assert program.skipped.len == 0, program.skipped.str()
	for name in ['swap', 'shift', 'halves'] {
		statuses := multi_statuses(program, name, config)!
		assert statuses.len > 0 && statuses.all(it == .proved), name
	}
}

fn test_branch_assignments_keep_correlated_values() ! {
	config := multi_config() or { return }
	source := "fn order(a int, b int) {
		lo, hi := if a > b { b, a } else { a, b }
		assert lo <= hi
		assert lo == a
	}
	fn swap(c bool, a u8, b u8) {
		mut x, mut y := a, b
		x, y = if c { y, x } else { x, y }
		assert (c && x == b && y == a) || (!c && x == a && y == b)
	}
	fn nested(c bool, n int) {
		value, label, found := if c {
			match n {
				0 { 0, 'zero', false }
				else { n, 'found', true }
			}
		} else {
			0, 'off', false
		}
		assert found == (c && n != 0)
		assert (label == 'found') == found
		assert !found || value == n
		assert value == 0
	}"
	for bits in [32, 64] {
		program := generate_partial('branches.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert multi_statuses(program, 'order', config)! == [Status.proved, .disproved]
		assert multi_statuses(program, 'swap', config)! == [Status.proved]
		assert multi_statuses(program, 'nested', config)! == [Status.proved, .proved, .proved,
			.disproved]
	}
}

fn test_branch_assignments_forget_only_unmatched_enum_results() ! {
	config := multi_config() or { return }
	program := generate_partial('enum.v', 'enum Kind { first second }
	fn check(k Kind) {
		a, b := match k {
			.first { 1, true }
			.second { 2, false }
		}
		assert k != .first || (a == 1 && b)
		assert b == (a == 1)
	}', 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert multi_statuses(program, 'check', config)! == [Status.proved, .disproved]
}

fn test_branch_assignment_accounts_for_a_sibling_call() ! {
	config := multi_config() or { return }
	program := generate_partial('order.v', 'struct Box {
	mut:
		value int
	}
	fn bump(mut box Box) int {
		box.value = 1
		return 1
	}
	fn check(c bool) {
		mut box := Box{}
		x, y := if c { box.value, bump(mut box) } else { 0, 0 }
		assert c || (x == 0 && y == 0)
		assert x == 0
	}', 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert multi_statuses(program, 'check', config)! == [Status.proved, .disproved]
}

fn test_multiple_assignment_and_implicit_receivers_are_not_trusted() ! {
	config := multi_config() or { return }
	for label, source in {
		'results of a call':       'fn split(x int) (int, int) {
	return x, 0
}
fn check(n int) {
	mut q := 1
	mut r := 1
	q, r = split(n)
	assert q == 1
}
'
		'sequential reading':      'fn check(a int, b int) {
	mut x, mut y := a, b
	x, y = y, x
	assert x == a || a == b
}
'
		'implicit receiver write': 'fn C.vaudit_write(p voidptr)
struct Conn {
mut:
	n int
}
fn (c &Conn) touch() {
	C.vaudit_write(voidptr(c))
}
fn check(mut c Conn) {
	before := c.n
	c.touch()
	assert c.n == before
}
'
	} {
		program := generate_partial('multi.c.v', source, 64)!
		for status in multi_statuses(program, 'check', config)! {
			assert status != .proved, label
		}
	}
}

const multi_audit_cases = {
	'multiple assignment in an invariant loop': "fn check(n int) {
	mut i := 0
	mut a := 1
	mut b := 2
	for i < n {
		assert i >= 0, 'invariant'
		a, b = 5, 6
		i = i + 1
	}
	assert a == 1
}
"
	'value passed to an alias of a reference':  'fn C.memset(p voidptr, c int, n usize) voidptr
struct Conn {
mut:
	n int
}
type ConnRef = &Conn
fn zero(c ConnRef) {
	unsafe { C.memset(voidptr(c), 0, 8) }
}
fn check() {
	mut c := Conn{
		n: 1
	}
	zero(c)
	assert c.n == 1
}
'
}

fn test_multiple_assignment_audit_cases_are_not_proved() ! {
	config := multi_config() or { return }
	for label, source in multi_audit_cases {
		program := generate_partial('audit.c.v', source, 64)!
		statuses := multi_statuses(program, 'check', config)!
		for status in statuses {
			assert status != .proved, label
		}
	}
}

fn test_multiple_results_from_value_branches() ! {
	config := multi_config() or { return }
	source := "fn divide(n u32, d u32) (u32, u32) {
		return if d == 0 { 0, 0 } else { n / d, n % d }
	}
	struct Probe { method string }
	fn pick(probe Probe, a []string) (int, string) {
		return match probe.method {
			'first' { int(probe.method[0]), a[0] }
			else { 10 / a.len, '' }
		}
	}"
	for bits in [32, 64] {
		program := generate_partial('branches.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.functions == 2
		assert program.obligations.any(it.description.ends_with(': n / d'))
		assert program.obligations.any(it.description.ends_with(': n % d'))
		assert program.obligations.any(it.description.ends_with(': probe.method[0]'))
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				failures << goal.description
			} else {
				assert result.status == .proved, goal.description
			}
		}
		assert failures.len == 2, failures.str()
		assert 'element index is in bounds: a[0]' in failures
		assert 'division divisor is nonzero: 10 / a.len' in failures
	}
}
