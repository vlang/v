module verify

import os

// Enums with literal members, `unsafe` blocks, string interpolation and
// struct operator overloads.

const enum_source = "enum Color {
	red
	green = 5
	blue
}
@[flag]
enum Perm {
	read
	write
	exec
}
enum Computed {
	a = 1 + 1
}
struct Pen {
	color Color
	width int
}
struct V2 {
mut:
	x int
}
fn (a V2) + (b V2) V2 { return V2{ x: a.x } }
fn is_cool(c Color) bool { return c == .green || c == Color.blue }
fn code(c Color) int {
	mut n := 0
	match c {
		.red { n = 1 }
		.green, .blue { n = 2 }
	}
	return n
}
fn pick(flag bool) Color {
	if flag { return .blue }
	return Color.red
}
fn pen() Pen {
	p := Pen{ color: .green }
	assert p.color == .green
	assert int(Color.blue) == 6
	assert int(Perm.exec) == 4
	return p
}
fn uses() bool { return is_cool(.blue) }
fn computed(c Computed) bool { return c == .a }
fn label(n int, name string) string { return 'item \${n + 1}: \${name}' }
fn get(a []int, i int) int { return unsafe { a[i] } }
fn sum(a V2, b V2) V2 { return a + b }
"

fn test_enums_unsafe_interpolation_and_operators() ! {
	program := generate_partial('enums.v', enum_source, 64)!
	assert program.skipped.len == 1, program.skipped.str()
	// Computed member values are not modeled.
	assert program.skipped[0].function_name == 'computed'
	assert program.obligations.any(it.function_name == 'label' && it.description.contains('addition'))
	assert program.obligations.any(it.function_name == 'get' && it.description.contains('in bounds'))
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		eprintln('Skipping enum solver checks with ${kind}')
		return
	}
	config := SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
	for obligation in program.obligations.filter(it.function_name == 'pen') {
		assert check(obligation, config)!.status == .proved, obligation.description
	}
}

fn test_enum_members_need_a_context() ! {
	program := generate_partial('context.v', 'enum Color {
	red
}
fn f() bool {
	x := .red
	return true
}
', 64)!
	assert program.skipped.len == 1
	assert program.skipped[0].reason.contains('needs an enum type')
}
