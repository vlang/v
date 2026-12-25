module verify

import os

// Programs whose false claims were once proved, and operators on values that the
// proof does not model.

fn findings_config() ?SolverConfig {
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

// refuses reports whether `check` is skipped or some goal of it is not proved.
fn refuses(source string, config SolverConfig) !bool {
	program := generate_partial('finding.v', source, 64)!
	if program.skipped.any(it.function_name == 'check') { return true }
	goals := program.obligations.filter(it.function_name == 'check')
	assert goals.len > 0
	for goal in goals {
		if check(goal, config)!.status != .proved { return true }
	}
	return false
}

fn test_symbols_of_a_validated_defer_are_not_reused() ! {
	config := findings_config() or { return }
	program := generate_partial('defers.v', 'struct Row { items []int }
fn check(r &Row, a u8, b u8) int {
	mut y := 0
	defer { y = r.items.len }
	a1 := int(a) + 1
	a2 := a1 + int(b)
	a3 := a2 + 7
	l := r.items.len
	assert l == a3
	return y + l
}',
		64)!
	assert program.skipped.len == 0, program.skipped.str()
	claims := program.obligations.filter(it.description.starts_with('assertion'))
	assert claims.len == 1
	assert check(claims[0], config)!.status == .disproved
	assert refuses('type Pct = int in 0 .. 100
struct Row { rates []Pct items []int }
fn check(r &Row) int {
	mut y := 0
	defer { if r.rates.len > 0 { y = r.rates[0] } }
	if r.items.len > 0 {
		x := r.items[0]
		assert x <= 100
	}
	return y
}',
		config)!
}

fn test_a_continue_keeps_the_change_of_an_iterated_length() ! {
	config := findings_config() or { return }
	types := 'fn fail(i int) !int { return error("no") }
fn C.grow(voidptr)
'
	assert refuses(types + 'fn check() int {
	mut a := [1]
	mut c := 0
	for i in 0 .. a.len {
		if c > 3 { break }
		c++
		_ := fail(i) or {
			unsafe { C.grow(&a) }
			continue
		}
	}
	assert c == 1
	return c
}',
		config)!
	assert refuses(types + 'fn check() int {
	mut a := [1]
	mut c := 0
	for _ in 0 .. 63 {}
	for x in a {
		c++
		_ := fail(x) or {
			if a.len < 5 { a << 1 }
			continue
		}
	}
	assert c <= 1
	return c
}',
		config)!
}

fn test_str_methods_of_aliases_and_enums_are_unseen_code() ! {
	config := findings_config() or { return }
	types := 'type MyInt = int
type Name = string
enum Color { red green }
fn C.poke(voidptr)
fn (m MyInt) str() string { C.poke(unsafe { nil }) return "x" }
fn (m Name) str() string { C.poke(unsafe { nil }) return "x" }
fn (c Color) str() string { C.poke(unsafe { nil }) return "x" }
'
	for body in [
		'x := m
	s := "\${x}"',
		'mut x := m
	if n > 0 { x = k }
	s := "\${x}"',
		'mut x := m
	if n > 0 { x = k }
	s := x.str()',
		's := "\${MyInt(n)}"',
		'mut x := m
	for _ in 0 .. 100 { x = k }
	s := "\${x}"',
		'mut x := c
	if n > 0 { x = Color.red }
	s := "\${x}"',
		'mut x := t
	if n > 0 { x = Name("a") }
	s := "\${x}"',
	] {
		source := types + 'fn check(n int, m MyInt, k MyInt, c Color, t Name) int {
	mut a := [1, 2]
	unsafe { C.poke(&a[0]) }
	a[0] = 5
	${body}
	assert a[0] == 5
	return s.len
}'
		assert refuses(source, config)!, body
	}
	// Without such a method, the interpolation of a number runs no code.
	assert !refuses('fn C.poke(voidptr)
fn check(n int) int {
	mut a := [1, 2]
	unsafe { C.poke(&a[0]) }
	a[0] = 5
	s := "\${n}"
	assert a[0] == 5
	return s.len
}',
		config)!
}

const operand_types = 'struct Point { x f32 y f32 }
struct Conf { name string on bool pos Point tags []string }
struct Holder { conf &Conf = unsafe { nil } }
fn C.poke(voidptr)
'

fn test_operators_on_unmodeled_values() ! {
	config := findings_config() or { return }
	// Each function has one goal, which must fail.
	for source in [
		'fn check(h Holder) f32 { return h.conf.pos.x / h.conf.pos.y }',
		'fn check(h Holder, a f32) bool { r := a / h.conf.pos.y return r > 1 }',
		'fn check(p Point, q Point) f32 { d := p.x - q.x assert d == 0 return d }',
		'fn check(h Holder) { assert h.conf.name == "" }',
		'fn check(h Holder) { assert h.conf.tags != ["a"] }',
		'fn check(h Holder, n int) { assert h.conf.on && n > 0 || n == 5 }',
		'fn check() u8 {
	mut x := u8(1)
	p := &x
	q := unsafe { p + 0 }
	C.poke(q)
	assert x == 1
	return x
}',
	] {
		program := generate_partial('operands.v', operand_types + source, 64)!
		assert program.skipped.len == 0, program.skipped.str()
		assert refuses(operand_types + source, config)!, source
	}
	assert !refuses(operand_types + 'fn check(h Holder, n int) {
	if h.conf.on && n > 2 { assert n > 1 }
	if n > 2 && !(h.conf.name == "a") { assert n > 1 }
}',
		config)!
	// Two numbers of an unknown type have an unknown result.
	program := generate_partial('generic.v', 'fn add[T](a T, b T) T { return a + b }
fn check() int { return 1 }',
		64)!
	assert program.skipped.len == 0, program.skipped.str()
}

const overload_types = 'type Mm = int
enum Color { red green }
struct Cell { mut: a int }
fn C.poke(voidptr)
fn (x Mm) == (y Mm) bool { C.poke(unsafe { nil }) return int(x) == int(y) }
fn (x Mm) str() string { C.poke(unsafe { nil }) return "m" }
fn (x Color) str() string { C.poke(unsafe { nil }) return "c" }
fn (x &Cell) == (y &Cell) bool { C.poke(x) return x.a == y.a }
'

fn test_overloads_and_str_methods_change_escaped_locals() ! {
	config := findings_config() or { return }
	for body in [
		's := "\${ms}"
	assert x == 5',
		's := "\${[Color.red, .green]}"
	assert x == 5',
		's := "\${[m]}"
	assert x == 5',
		's := [m].str()
	assert x == 5',
		'if m == 0 { return 0 }
	assert x == 5',
		'if 0 != m { return 0 }
	assert x == 5',
		'mut a := [1, 2, 3]!
	x = 1
	a[x] = if c == d { 1 } else { 2 }',
	] {
		source := overload_types + 'fn check(m Mm, ms []Mm, c &Cell, d &Cell) int {
	mut x := 1
	unsafe { C.poke(&x) }
	x = 5
	${body}
	return 1
}'
		assert refuses(source, config)!, body
	}
}

fn test_values_of_unknown_types_keep_their_goals() ! {
	config := findings_config() or { return }
	for source in [
		// V rounds the product to `f32`.
		'type Num = f32 | f64
fn check(s Num) f64 {
	if s is f32 {
		r := s * 7.0
		assert r != 7.500000476837158
		return r
	}
	return 0
}',
		'type Num = int | string
fn check(s Num) u8 {
	if s is int { return u8(s) }
	return 0
}',
		// A constant of literals takes the type of the other operand.
		'const scale = 7.0
type Num = f32 | f64
fn check(s Num) f64 {
	if s is f32 {
		r := s * scale
		assert r != 7.500000476837158
		return r
	}
	return 0
}',
		'struct Pair { mut: lo int hi int } invariant lo <= hi
fn (x Pair) == (y Pair) bool { return x.lo == y.lo && x.hi == y.hi }
fn check(a Pair, ps []Pair, n int) bool {
	mut p := a
	p.lo = n
	return ps == [p]
}',
	] {
		assert refuses(source, config)!, source
	}
	// The bits of a pointer are any integer.
	program := generate_partial('pointer.v', 'fn check(p voidptr) u64 { return u64(p) }', 64)!
	assert program.skipped.len == 0
	assert program.obligations.len == 0
}

fn test_a_declared_float_operand_gives_the_type_of_an_operation() ! {
	program := generate_partial('widened.v', 'type Num = f32 | f64
fn check(s Num, w f64, rows []f64) f64 {
	if s is f32 {
		a := s * w
		b := (1.0 - w) * s
		return a * b + rows[0] * s + s * (w * w + 1.0)
	}
	return 0
}',
		64)!
	assert program.skipped.len == 0, program.skipped.str()
}

fn test_c_values_cast_to_any_integer() ! {
	config := findings_config() or { return }
	program := generate_partial('c.v', 'fn check(n int) u8 {
	mask := C.O_CREAT | C.O_EXCL
	half := C.errno / 2
	return u8(mask) | u8(half) | u8(n | C.O_CREAT) | u8(C.O_EXCL)
}',
		64)!
	assert program.skipped.len == 0, program.skipped.str()
	for goal in program.obligations {
		assert check(goal, config)!.status == .proved, goal.description
	}
}
