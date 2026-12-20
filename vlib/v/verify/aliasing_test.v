module verify

import os

// Each program below compiles with V and fails its final assertion at run
// time (the C helper zeroes memory). The verifier must never prove these
// assertions: it may skip the function or report that the goal can fail.

const aliasing_cases = {
	'immutable array stored in a mut field':  'struct H {
mut:
	items []int
}
fn ext(a []int) {
	mut h := H{ items: a }
	h.items[0] = 5
	for {}
}
fn t() {
	a := [1, 2]
	ext(a)
	assert a[0] == 1
}
'
	'immutable map stored in a mut field':    'struct H {
mut:
	m map[int]int
}
fn ext(m map[int]int) {
	mut h := H{ m: m }
	h.m[1] = 5
	for {}
}
fn t() {
	mut m := map[int]int{}
	m[1] = 1
	ext(m)
	assert m[1] == 1
}
'
	'mut array behind an opaque pointer':     'fn C.vaudit_zero(p voidptr, n int)
fn t(mut a []int, p voidptr) {
	if a.len < 1 { return }
	a[0] = 5
	C.vaudit_zero(p, 8)
	assert a[0] == 5
}
'
	'two references to one local':            'fn C.vaudit_zero(p voidptr, n int)
fn t(a &int, b &int) {
	y := *b
	C.vaudit_zero(a, 8)
	assert *b == y
}
'
	'one local passed by reference twice':    'fn C.vaudit_zero(p voidptr, n int)
fn g(a &int, b &int) { C.vaudit_zero(a, 8) }
fn t() {
	mut x := 7
	g(&x, &x)
	assert x == 7
}
'
	'array result with a reference':          'fn C.vaudit_zero(p voidptr, n int)
fn h(a &int) []int {
	C.vaudit_zero(a, 8)
	return []int{}
}
fn t() {
	mut x := 7
	arr := h(&x)
	assert x == 7
}
'
	'checked callee hands an array to C':     'fn C.zap_arr(a []int)
fn poke(a []int) int {
	C.zap_arr(a)
	return 0
}
fn t() {
	b := [1, 2]
	r := poke(b)
	assert b[0] == 1
}
'
	'arrays that share a buffer':             'fn C.zap_arr(a []int)
fn t() {
	b := [1, 2]
	c := b
	C.zap_arr(c)
	assert b[0] == 1
}
'
	'pointer kept by an earlier call':        'struct Holder {
mut:
	p &int = unsafe { nil }
	n int
}
fn stash(mut h Holder, p &int) { h.p = p }
fn write(h Holder) { unsafe { *h.p = 7 } }
fn t() {
	mut x := 1
	mut h := Holder{}
	stash(mut h, &x)
	x = 1
	write(h)
	assert x == 1
}
'
	'clone method of an array alias':         'type Ids = []int
fn (i Ids) clone() Ids { return Ids([99]) }
fn t(a Ids) {
	if a.len == 1 && a[0] == 1 {
		b := a.clone()
		assert b[0] == 1
	}
}
'
	'address of a whole array':               'fn C.vaudit_zero(p voidptr, n int)
fn t() {
	mut a := [1, 2, 3]
	C.vaudit_zero(&a, 32)
	assert a.len == 3
}
'
	'slice of an array passed to C':          'fn C.zap_arr(a []int)
fn t(a []int) {
	if a.len < 3 { return }
	old := a[1]
	C.zap_arr(a[1..])
	assert a[1] == old
}
'
	'slice of an array kept in a local':      'fn C.zap_arr(a []int)
fn t(a []int) {
	if a.len < 3 { return }
	old := a[1]
	b := a[1..]
	C.zap_arr(b)
	assert a[1] == old
}
'
	'reference into a fixed array field':     'struct S {
mut:
	arr [4]int
}
fn t(mut s S, p &int) {
	old := *p
	s.arr[0] = old + 1
	assert *p == old
}
'
	'interface beside a mut struct':          'interface Getter {
	x int
}
struct S {
mut:
	x int
}
fn t(mut s S, g Getter) {
	old := g.x
	if old > 100 || old < 0 { return }
	s.x = old + 1
	assert g.x == old
}
'
	'str method run by an interpolation':     'fn C.keep(p voidptr)
fn C.poke()
struct B {
	n int
}
fn (b B) str() string {
	C.poke()
	return ""
}
fn t(b B) {
	mut x := 0
	C.keep(voidptr(&x))
	x = 0
	s := "\${b}"
	assert x == 0
}
'
	'parameter buffer kept by the caller':    'fn C.poke()
fn t(mut a []i64) {
	if a.len != 3 || a[1] != 2 {
		return
	}
	C.poke()
	assert a[1] == 2
}
'
	'immutable parameter kept by the caller': 'fn C.poke()
fn t(a []i64) {
	if a.len != 3 || a[1] != 2 {
		return
	}
	mut n := i64(0)
	for x in a {
		n += x
		C.poke()
	}
	assert n == 6
}
'
	'range bound of an array that shrinks':   'fn C.vaudit_shrink(p voidptr)
fn t(mut a []int) {
	if a.len > 10 { return }
	n0 := a.len
	mut n := 0
	for i in 0 .. a.len {
		if i == 0 { C.vaudit_shrink(&a) }
		n++
	}
	assert n == n0
}
'
}

fn test_aliased_writes_are_never_proved_away() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		eprintln('Skipping aliasing solver checks with ${kind}')
		return
	}
	config := SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
	for label, source in aliasing_cases {
		program := generate_partial('aliasing.c.v', source, 64)!
		if program.skipped.any(it.function_name == 't') { continue }
		goals := program.obligations.filter(it.function_name == 't'
			&& it.description.starts_with('assertion'))
		assert goals.len > 0, label
		for goal in goals {
			assert check(goal, config)!.status != .proved, '${label}: ${goal.description}'
		}
	}
}

fn test_types_of_other_modules_resolve_in_their_module() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		eprintln('Skipping cross-module alias solver checks with ${kind}')
		return
	}
	config := SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
	// `main` declares its own `Inner`, a u8; the values come from `mm.Inner`, an i64.
	program := generate_sources([
		SourceFile{
			file:          'mm/mm.v'
			module_name:   'mm'
			is_dependency: true
			source:        "module mm
pub type Inner = i64
pub type D = Inner
pub fn big() Inner {
	mut m := map[string]int{}
	m['a'] = 1000
	mut t := i64(0)
	for _, v in m { t += v }
	return Inner(t)
}
"
		},
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			imports:     {
				'mm': 'mm'
			}
			source:      'import mm
type Inner = u8
fn chain(x mm.D) { assert i64(x) <= 255 }
fn result() {
	x := mm.big()
	assert i64(x) <= 255
}
'
		},
	], 64)!
	for name in ['chain', 'result'] {
		if program.skipped.any(it.function_name == name) { continue }
		for goal in program.obligations.filter(it.function_name == name
			&& it.description.starts_with('assertion')) {
			assert check(goal, config)!.status != .proved, name
		}
	}
}

fn test_string_slices_read_the_bytes_of_their_string() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		eprintln('Skipping string slice solver checks with ${kind}')
		return
	}
	config := SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
	program := generate_partial('slices.v', 'fn good(s string) {
	if s.len < 3 { return }
	x := s[1..3]
	assert x.len == 2
	assert x[0] == s[1]
	assert s[1..].len == s.len - 1
	assert s[..2][1] == s[1]
}
fn shifted(s string) {
	if s.len < 3 { return }
	assert s[1..][0] == s[0]
}
fn unchecked(s string, n int) string {
	return s[n..]
}
', 64)!
	assert program.skipped.len == 0
	for goal in program.obligations.filter(it.function_name == 'good') {
		assert check(goal, config)!.status == .proved, goal.description
	}
	for name in ['shifted', 'unchecked'] {
		goals := program.obligations.filter(it.function_name == name)
		assert goals.any(check(it, config)!.status == .disproved), name
	}
}
