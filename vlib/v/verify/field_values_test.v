module verify

import os

// Calls through function fields, positional and update literals, `$if` values,
// array searches and signatures of files that a build leaves out.

fn field_values_config() ?SolverConfig {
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

// assertion_statuses checks the assertions of `name` in source order.
fn assertion_statuses(program Program, name string, config SolverConfig) ![]Status {
	assert program.skipped.all(it.function_name != name), program.skipped.str()
	mut result := []Status{}
	for goal in program.obligations.filter(it.function_name == name
		&& it.description.starts_with('assertion')) {
		result << check(goal, config)!.status
	}
	return result
}

fn test_float_field_initializers_and_writes_use_storage_precision() ! {
	config := field_values_config() or { return }
	source := 'const tenth = 0.1
const derived = tenth + 0.0
const zero = tenth - tenth
struct Reading {
mut:
	value f64
	narrow f32
	tag int
}
struct Outer {
mut:
	inner Reading
}
fn touch(mut buf []int) int {
	if buf.len > 0 { buf[0] = 1 }
	return 0
}
fn pick(a int, _ int) int { return a }
fn readings(flag bool) {
	x := f32(0.1)
	full := f64(x) + 0.1
	rounded := f32(full)
	mut a := Reading{value: x + derived, narrow: derived + x}
	assert a.value == full
	assert a.narrow == rounded
	b := Reading{x + derived, 0.0, if flag { 1 } else { 0 }}
	assert b.value == rounded
	c := Reading{tag: if flag { 1 } else { 0 }, value: x + derived}
	assert c.value == full
	d := Reading{...a, value: -(x + derived), tag: if flag { 1 } else { 0 }}
	assert d.value == -full
	e := Reading{value: f64(x + derived), tag: if flag { 1 } else { 0 }}
	assert e.value == full
	mut buf := [0]
	f := Reading{value: x + derived, tag: pick(buf.len, touch(mut buf))}
	g := Reading{value: x + derived, tag: pick(1, touch(mut buf))}
	assert f.value == rounded
	assert g.value == full
	a.value = -(x + derived)
	a.narrow = -(x + derived)
	assert a.value == -full
	assert a.narrow == -rounded
	mut o := Outer{}
	o.inner.value = x + derived
	o.inner.narrow = x + derived
	assert o.inner.value == full
	assert o.inner.narrow == rounded
}
fn wrong(flag bool) {
	x := f32(0.1)
	a := Reading{value: x + derived, tag: if flag { 1 } else { 0 }}
	assert a.value == f64(x) + 0.1
}
fn unordered(x f32) {
	a := Reading{value: x + derived}
	if x != x { assert a.value == a.value }
}
fn divide(x f32) f32 {
	a := Reading{narrow: x / zero}
	return a.narrow
}
fn write(x f32) f64 {
	mut a := Reading{}
	a.value = x / zero
	return a.value
}'
	for bits in [32, 64] {
		program := generate_partial('readings.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				failures << goal.function_name
			} else {
				assert result.status == .proved, '${bits}: ${goal.description}: ${result.detail}'
			}
		}
		assert program.obligations.filter(it.function_name == 'readings'
			&& it.description.starts_with('assertion')).len == 12
		failures.sort()
		assert failures == ['divide', 'unordered', 'write', 'wrong']
	}
}

fn test_function_fields_and_aliases_are_abstract_calls() ! {
	config := field_values_config() or { return }
	program := generate_partial('fields.v', 'type Handler = fn (int) int
struct Options {
	write  fn (mut []int, int) int = unsafe { nil }
	handle Handler                 = unsafe { nil }
}
struct Fold[T] {
	op fn (T, T) T = unsafe { nil }
}
fn (f Fold[T]) join(a T, b T) T {
	return f.op(a, b)
}
fn call(o Options, x int) int {
	k := x
	y := o.handle(x)
	assert k == x
	assert y == 0
	return y
}
fn alias(h Handler, x int) {
	assert h(x) == x
}
fn change(o Options) {
	mut a := [1, 2, 3]
	o.write(mut a, 1)
	assert a.len == 3
}
',
		64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert assertion_statuses(program, 'call', config)! == [Status.proved, .disproved]
	assert assertion_statuses(program, 'alias', config)! == [Status.disproved]
	assert assertion_statuses(program, 'change', config)! == [Status.disproved]
}

fn test_unchecked_ranges_and_invariants_rule_out_indirect_calls() ! {
	program := generate_partial('ranges.v', 'type Small = int in 0..10
struct Span {
mut:
	lo int
	hi int
} invariant hi - lo < 3
interface Shower {
	show(s Span) int
	small(x Small) int
}
struct Table {
	show fn (Span) int = unsafe { nil }
}
fn value(f fn (Span) int) int {
	mut s := Span{ lo: 0, hi: 1 }
	s.hi = 100
	return f(s)
}
fn field(t Table) int {
	mut s := Span{ lo: 0, hi: 1 }
	s.hi = 100
	return t.show(s)
}
fn method(f Shower) int {
	mut s := Span{ lo: 0, hi: 1 }
	s.hi = 100
	return f.show(s)
}
fn ranged(f fn (Small) int, x int) int {
	return f(x)
}
fn ranged_method(f Shower, x int) int {
	return f.small(x)
}
fn ranged_list(f fn ([]Small) int, a []int) int {
	return f(a)
}
', 64)!
	for name in ['value', 'field', 'method', 'ranged', 'ranged_method', 'ranged_list'] {
		skipped := program.skipped.filter(it.function_name == name)
		assert skipped.len == 1, name
	}
}

fn test_positional_and_update_literals() ! {
	config := field_values_config() or { return }
	program := generate_partial('literals.v', "struct Size {
mut:
	w int
	h int = 5
	s string
}
struct Box[T] {
	v T
	n int
}
fn positional(a int, b int) {
	s := Size{a, b, 'x'}
	assert s.w == a
	assert s.h == b
	assert s.h == a
}
fn update(p Size, v int) {
	q := Size{ ...p, h: v }
	assert q.w == p.w
	assert q.h == v
	assert q.h == p.h
}
fn bump(mut p Size) int {
	p.w = 50
	return 7
}
fn order() {
	mut p := Size{1, 2, ''}
	q := Size{ ...p, h: bump(mut p) }
	assert q.w == 1
	assert p.w == 1
}
fn boxed(b Box[int], v int) Box[int] {
	return Box[int]{ ...b, n: v }
}
",
		64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert assertion_statuses(program, 'positional', config)! == [Status.proved, .proved, .disproved]
	assert assertion_statuses(program, 'update', config)! == [Status.proved, .proved, .disproved]
	assert assertion_statuses(program, 'order', config)! == [Status.proved, .disproved]
}

fn test_literals_check_struct_invariants() ! {
	config := field_values_config() or { return }
	program := generate_partial('invariants.v', 'struct Pair {
	lo int
	hi int
} invariant lo <= hi
fn positional() Pair {
	return Pair{2, 1}
}
fn update(p Pair) Pair {
	return Pair{ ...p, hi: 0 }
}
',
		64)!
	assert program.skipped.len == 0, program.skipped.str()
	for name in ['positional', 'update'] {
		goals := program.obligations.filter(it.function_name == name
			&& it.description.starts_with('invariant of Pair'))
		assert goals.len > 0, name
		mut disproved := false
		for goal in goals {
			if check(goal, config)!.status == .disproved { disproved = true }
		}
		assert disproved, name
	}
}

fn test_compile_time_conditional_values() ! {
	config := field_values_config() or { return }
	program := generate_partial('comptime.v', 'fn choose() {
	a := $if native { 1 } $else { 2 }
	assert a == 2
	b := $if special ? { 10 } $else { 20 }
	assert b == 10 || b == 20
	assert b == 10
}
',
		64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert assertion_statuses(program, 'choose', config)! == [Status.proved, .proved, .disproved]
}

const inactive_sources = [
	SourceFile{
		file:            'array.v'
		module_name:     'builtin'
		signatures_only: true
		source:          'module builtin
pub fn (a []string) join(sep string) string {
	return ""
}
'
	},
	SourceFile{
		file:            'impl_d_special.v'
		module_name:     'main'
		signatures_only: true
		is_inactive:     true
		source:          'module main
fn (mut c Counter) managed(x int) {
	c.n = x
}
fn present(mut c Counter) {
}
'
	},
	SourceFile{
		file:        'main.v'
		module_name: 'main'
		source:      "module main
struct Counter {
mut:
	n int
}
fn present(c Counter) {}
fn run(mut c Counter, x int) {
	k := x
	c.n = 1
	$if special ? {
		c.managed(x)
		assert k == x
	}
	assert c.n == 1
}
fn active(mut c Counter) {
	c.n = 1
	present(c)
	assert c.n == 1
}
fn search(a []string) {
	i := a.index('x')
	assert i >= -1
	assert i < a.len
	assert i == 0
}
fn joined() string {
	mut parts := []string{}
	parts << 'a'
	return parts.join(',')
}
fn mapped(a []int) string {
	return a.map('\${it}').join(',')
}
"
	},
]

fn test_inactive_files_supply_signatures_only() ! {
	config := field_values_config() or { return }
	program := generate_sources(inactive_sources, 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert assertion_statuses(program, 'run', config)! == [Status.proved, .disproved]
	// The declaration of the build decides, not the one that it leaves out.
	assert assertion_statuses(program, 'active', config)! == [Status.proved]
}

fn test_array_searches_and_joined_strings() ! {
	config := field_values_config() or { return }
	program := generate_sources(inactive_sources, 64)!
	assert assertion_statuses(program, 'search', config)! == [Status.proved, .proved, .disproved]
	for name in ['joined', 'mapped'] {
		assert program.skipped.all(it.function_name != name), program.skipped.str()
	}
}
