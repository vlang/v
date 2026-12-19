module verify

import os

// Reads through unmodeled values give fresh values of their declared types,
// and values that become unmodeled let the locals they point to escape.

fn opaque_reads_config() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		eprintln('Skipping unmodeled read solver checks with ${kind}')
		return none
	}
	return SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
}

fn statuses(program Program, name string, config SolverConfig) ![]Status {
	mut result := []Status{}
	for goal in program.obligations.filter(it.function_name == name
		&& it.description.starts_with('assertion')) {
		result << check(goal, config)!.status
	}
	return result
}

const opaque_read_source = 'struct Node[T] {
	val   T
	count int
	next  &Node[T] = unsafe { nil }
	m     map[string]int
}
struct H {
	buf []u8
	p   voidptr
	n   int
}
struct B {
mut:
	t Inner
	n int
}
struct Inner {
mut:
	start i64
}
fn (mut i Inner) reset() {
	i.start = 0
	for {}
}
fn nonneg(h H) {
	assert h.buf.len >= 0
}
fn positive(h H) {
	assert h.buf.len > 0
}
fn same_count(h Node[int]) {
	x := h.count
	assert x == h.count
}
fn null(h H) int {
	if h.p == unsafe { nil } {
		return 0
	}
	return 1
}
fn member(h Node[int], k string) bool {
	return k in h.m
}
fn field_receiver() {
	mut b := B{}
	b.n = 2
	b.t.reset()
	assert b.n == 2
}
fn field_receiver_changes() {
	mut b := B{}
	b.t.reset()
	assert b.t.start == 5
}
fn count_bytes(s string) int {
	if s.len > 3 {
		return 0
	}
	mut n := 0
	for c in s {
		if c == `a` {
			n++
		}
	}
	assert n <= s.len
	return n
}
fn label(n int, s string) ?string {
	if n < 0 {
		return none
	}
	return s + s
}
'

fn test_reads_through_unmodeled_values_are_fresh() ! {
	program := generate_partial('opaque_reads.v', opaque_read_source, 64)!
	for skipped in program.skipped {
		assert skipped.function_name == 'Inner.reset', skipped.str()
	}
	config := opaque_reads_config() or { return }
	assert statuses(program, 'nonneg', config)! == [Status.proved]
	assert statuses(program, 'positive', config)! == [Status.disproved]
	// Two reads of one unmodeled field are not related.
	assert statuses(program, 'same_count', config)! == [Status.disproved]
	assert statuses(program, 'field_receiver', config)! == [Status.proved]
	assert statuses(program, 'field_receiver_changes', config)! == [Status.disproved]
	assert statuses(program, 'count_bytes', config)!.all(it == .proved)
}

const escaping_cases = {
	'array stored in an unmodeled field':   'fn C.vaudit_zero(p voidptr)
struct H {
	buf []u8
	n   int
}
fn t() {
	a := [u8(1), 2]
	h := H{ buf: a }
	C.vaudit_zero(h)
	assert a[0] == 1
}
'
	'array stored and written by a callee': 'fn C.zap_arr(a []u8)
struct H {
	buf []u8
	n   int
}
fn poke(h H) {
	C.zap_arr(h.buf)
}
fn t() {
	a := [u8(1), 2]
	h := H{ buf: a }
	poke(h)
	assert a[0] == 1
}
'
	'address cast to voidptr':              'fn C.vaudit_zero(p voidptr)
fn t() {
	mut x := 1
	p := voidptr(&x)
	x = 5
	C.vaudit_zero(&u8(p))
	assert x == 5
}
'
	'element address cast to a pointer':    'fn C.vaudit_zero(p voidptr)
fn t() {
	a := [1, 2]
	p := &u8(&a[0])
	C.vaudit_zero(p)
	assert a[0] == 1
}
'
	'array appended to an array of arrays': 'fn C.zap_arrs(a [][]int)
fn t() {
	a := [1, 2]
	mut list := [][]int{}
	list << a
	C.zap_arrs(list)
	assert a[0] == 1
}
'
}

fn test_values_that_become_unmodeled_escape() ! {
	config := opaque_reads_config() or { return }
	for label, source in escaping_cases {
		program := generate_partial('escapes.c.v', source, 64)!
		if program.skipped.any(it.function_name == 't') { continue }
		results := statuses(program, 't', config)!
		assert results.len > 0, label
		assert !results.contains(.proved), label
	}
}
