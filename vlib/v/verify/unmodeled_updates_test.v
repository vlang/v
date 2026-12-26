module verify

import os

// Values and memory that the proof does not model: they can be named, copied,
// updated and returned, and nothing is known about them.

fn updates_config() ?SolverConfig {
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

const update_types = 'type Percent = int in 0 .. 101
struct Node {
mut:
	n       int
	percent Percent
	values  []int
	next    &Node = unsafe { nil }
}
struct Holder {
mut:
	node &Node = unsafe { nil }
	k    int
}
'

// goal_statuses checks the goals of `check` whose description starts with or
// contains `kind`, in source order.
fn goal_statuses(source string, kind string, config SolverConfig) ![]Status {
	program := generate_partial('updates.v', update_types + source, 64)!
	assert program.skipped.all(it.function_name != 'check'), program.skipped.str()
	mut statuses := []Status{}
	for goal in program.obligations.filter(it.function_name == 'check'
		&& it.description.contains(kind)) {
		statuses << check(goal, config)!.status
	}
	return statuses
}

fn test_compound_updates_of_unmodeled_memory() ! {
	config := updates_config() or { return }
	// The old value is unknown, so the update can overflow.
	assert goal_statuses('fn check(mut h Holder) { h.node.n += 1 }', 'overflow', config)! == [
		Status.disproved,
	]
	assert goal_statuses('fn check(mut h Holder) { h.node.n++ }', 'overflow', config)! == [
		Status.disproved,
	]
	assert goal_statuses('fn check(mut h Holder) { h.node.values[2] |= 4 }', 'in bounds', config)! == [
		Status.disproved,
	]
	assert goal_statuses('fn check(mut h Holder) {
	if h.node.values.len > 2 { h.node.values[2] |= 4 }
	k := h.k
	assert k == h.k
}',
		'in bounds', config)! == [Status.proved]
	assert goal_statuses('fn check(mut h Holder) {
	x := h.node.n
	h.node.n |= 1
	assert h.node.n == x
}', 'assertion', config)! == [
		Status.disproved,
	]
	program := generate_partial('updates.v', update_types + 'fn check(mut h Holder, v int) { h.node.percent = v }', 64)!
	assert program.skipped.len == 1
}

fn test_writes_to_c_globals() ! {
	config := updates_config() or { return }
	assert goal_statuses('fn check() {
	k := 1
	C.errno = 0
	assert k == 1
	assert C.errno == 0
}', 'assertion', config)! == [Status.proved, .disproved]
}

fn test_membership_preserves_scalar_facts_and_leaves_opaque_elements_unknown() ! {
	config := updates_config() or { return }
	assert goal_statuses('fn check(a []int, words []string, x int, s string) {
	k := x
	if x in a || s in words { return }
	assert k == x
	assert x !in a
	assert s !in words
}',
		'assertion', config)! == [Status.proved, .proved, .disproved]
}

fn test_array_views() ! {
	config := updates_config() or { return }
	assert goal_statuses('fn check(mut a []int) {
	if a.len < 4 { return }
	v := a[1..3]
	assert v.len == 2
	t := v[0]
	a[1] = 7
	assert v[0] == t
	assert a.len >= 4
}',
		'assertion', config)! == [Status.proved, .disproved, .proved]
	assert goal_statuses('fn C.poke(voidptr)
fn check(a []int) {
	if a.len < 3 { return }
	t := a[1]
	v := a[1..2]
	C.poke(v.data)
	assert a[1] == t
}',
		'assertion', config)! == [Status.disproved]
	assert goal_statuses('fn check(a []int, i int) int {
	v := a[i..]
	return v.len
}',
		'slice bound', config)! == [Status.disproved, .disproved]
	assert goal_statuses('fn check(a []int, i int) int {
	if i < 0 || i > a.len { return 0 }
	v := a[i..]
	return v.len
}',
		'slice bound', config)! == [Status.proved, .proved]
}

fn test_functions_with_unmodeled_results() ! {
	config := updates_config() or { return }
	assert goal_statuses('fn split(s string) (string, int) {
	if s.len == 0 { return s, 0 }
	return s[..1], s[0]
}
fn forward(s string) (string, int) { return split(s) }
fn check(s string) {
	a, b := forward(s)
	assert a.len >= 0
	assert b == 0
}',
		'assertion', config)! == [Status.proved, .disproved]
}
