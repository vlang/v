module verify

import os

// Nested structs, fixed array and string fields, literal defaults and
// value-neutral struct attributes are part of the record model.

const record_source = '@[heap]
struct Point {
mut:
	x int
	y int = 3
}

@[params]
struct Line {
mut:
	a     Point
	b     Point
	name  string
	steps [4]u8
	tag   int @[required]
}

fn length(l Line) int { return l.b.x - l.a.x }
fn make(n int) Line {
	mut l := Line{}
	l.a = Point{ x: n }
	assert l.a.y == 3
	assert l.steps[2] == 0
	assert l.name.len == 0
	return l
}
fn step(l Line, i int) u8 { return l.steps[i] }
fn named(n string) Line {
	mut l := Line{ name: n }
	assert l.name.len == n.len
	l.name = "ab"
	assert l.name.len == 2
	return l
}
fn branch(flag bool, l Line) Line {
	mut r := l
	if flag { r.name = "x" } else { r.b = Point{ x: 1 } }
	assert flag || r.b.x == 1
	return r
}
'

fn record_program() !Program {
	return generate_partial('records.v', record_source, 64)!
}

fn test_nested_array_and_string_fields_are_modeled() ! {
	program := record_program()!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.functions == 5
	assert program.obligations.any(it.function_name == 'length' && it.description.contains('subtraction'))
	assert program.obligations.any(it.function_name == 'step' && it.description.contains('in bounds'))
}

fn test_record_facts_are_proved_and_refuted_by_the_solver() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		eprintln('Skipping record solver checks with ${kind}')
		return
	}
	config := SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
	program := record_program()!
	for obligation in program.obligations {
		expected := if obligation.function_name in ['length', 'step'] {
			Status.disproved
		} else {
			Status.proved
		}
		assert check(obligation, config)!.status == expected, '${obligation.function_name}: ${obligation.description}'
	}
}

fn test_fields_of_unmodeled_struct_shapes_are_unknown() ! {
	program := generate_partial('shapes.v', 'union Bits {
	i int
	u u32
}
struct Embedding {
	Base
	x int
}
struct Base { y int }
struct Computed { x int = compute() }
fn compute() int { return 1 }
fn bits(b Bits) int { return b.i }
fn embedded(e Embedding) int { return e.y }
fn computed() int {
	c := Computed{}
	assert c.x == 0
	return c.x
}
', 64)!
	// Reading a declared scalar field of an unmodeled struct gives a fresh
	// value, also a field promoted from an embedded struct or of a union.
	assert program.skipped.all(it.function_name != 'bits')
	assert program.skipped.all(it.function_name != 'embedded')
	// A literal with a computed default runs it as unseen code; the field it
	// computes is not assumed to keep its zero value.
	assert program.skipped.all(it.function_name != 'computed'), program.skipped.str()
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return
	}
	config := SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
	for goal in program.obligations.filter(it.function_name == 'computed'
		&& it.description.starts_with('assertion')) {
		assert check(goal, config)!.status != .proved
	}
}

fn test_float_fields_preserve_precision_and_safety() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return
	}
	config := SolverConfig{ kind: kind, executable: solver, timeout_ms: 5000 }
	source := 'struct Reading {
mut:
	small f32
	wide f64 = -0.25
	scale f32 = 0.1
}
struct Box {
mut:
	r Reading
}
fn defaults() {
	r := Reading{}
	assert r.small == f32(0)
	assert r.wide == -0.25
	assert r.scale == f32(0.1)
}
fn writes(flag bool) {
	mut b := Box{}
	old_box := b
	b.r.wide += 0.5
	assert b.r.wide == 0.25
	assert old_box.r.wide == -0.25
	mut r := b.r
	if flag { r.small = 0.5 } else { r.small = 0.75 }
	assert !flag || r.small == f32(0.5)
	assert flag || r.small == f32(0.75)
	next := Reading{...r, wide: 1.5}
	assert next.small == r.small
	assert next.wide == 1.5
}
fn search() {
	a := [f32(0.1), -0.1, 0.1]
	r := Reading{wide: 0.1}
	assert r.wide !in a
	assert a.index(r.wide) == -1
	assert a.index((r.wide)) == 0
	assert a.last_index(-r.wide) == 1
	assert a.contains(r.wide + 0.0)
	assert a.index(f64(r.wide)) == -1
	assert r.scale in a
}
fn symbolic(a []f32, r Reading) {
	x := r.wide
	assert (r.wide in a) == a.contains(x)
	assert a.last_index(r.wide) == a.last_index(x)
}
fn precision() {
	r := Reading{small: 0.1, wide: 0.1}
	assert f64(r.small) == r.wide
}
fn nan(r Reading) {
	assert r.wide == r.wide
}
fn divide(r Reading) f32 {
	return f32(1) / r.small
}
fn negative_zero() {
	r := Reading{wide: -0.0}
	_ = 1.0 / r.wide
}'
	for bits in [32, 64] {
		program := generate_partial('float_fields.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion:')).len == 20
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				if goal.function_name in ['divide', 'negative_zero'] {
					assert goal.description.starts_with('floating-point divisor is nonzero:')
				} else {
					assert goal.description.starts_with('assertion:')
				}
				failures << goal.function_name
			} else {
				assert result.status == .proved, '${bits}: ${goal.function_name}: ${goal.description}: ${result.detail}'
			}
		}
		failures.sort()
		assert failures == ['divide', 'nan', 'negative_zero', 'precision']
	}
}
