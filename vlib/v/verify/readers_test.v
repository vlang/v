module verify

import os

// Calls of functions that only read keep what the caller knows about their arguments.

fn readers_config() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return none
	}
	return SolverConfig{ kind: kind, executable: solver, timeout_ms: 20000 }
}

const cursor_source = 'struct Cursor {
	text string
pub mut:
	pos int
	items []int
}
'

// As in a real run, the signatures of builtin are known, with operators of its types.
const builtin_source = SourceFile{
	file:            'builtin.v'
	module_name:     'builtin'
	signatures_only: true
	source:          'module builtin
fn (c u8) is_digit() bool { return true }
fn (s string) starts_with(p string) bool { return true }
fn (s string) == (a string) bool { return true }
fn (s string) < (a string) bool { return true }
fn (s string) + (a string) string { return a }
'
}

fn program_of(source string, bits int) !Program {
	main_source := SourceFile{ file: 'readers.v', module_name: 'main', source: source }
	return generate_selected([main_source, builtin_source], bits, Selection{})
}

// keeps_position reports whether `c.pos` is known to be unchanged after `call`.
fn keeps_position(declarations string, call string, config SolverConfig) !bool {
	source := cursor_source + declarations + '
fn caller(mut c Cursor) {
	before := c.pos
	${call}
	assert c.pos == before
}
'
	mut results := []bool{}
	for bits in [32, 64] {
		program := program_of(source, bits)!
		goals := program.obligations.filter(it.function_name == 'caller'
			&& it.description.starts_with('assertion'))
		assert goals.len > 0, source + program.skipped.str()
		results << goals.all(check(it, config)!.status == .proved)
	}
	assert results[0] == results[1]
	return results[0]
}

fn test_calls_of_functions_that_only_read() {
	config := readers_config() or { return }
	for declarations in [
		'fn (c &Cursor) peek() bool { return c.pos > 0 && c.text[c.pos - 1] == `a` }',
		'fn (c &Cursor) peek() int { if c.text.len == 0 { return -1 } return c.text[0] }',
		'fn (c &Cursor) peek() int {
	mut total := 0
	for i := 0; i < c.items.len; i++ {
		if c.items[i] < 0 { continue }
		total += c.items[i]
	}
	return total
}',
		'fn (c &Cursor) at(i int) u8 { return c.text[i] }
fn (c &Cursor) peek() bool { return c.at(0).is_digit() || c.text.starts_with("a") }',
		'enum Kind { one two }
fn (c &Cursor) peek() Kind { return if c.pos == 1 { Kind.one } else { Kind.two } }',
		'fn (c &Cursor) left(n int) bool { return if n > 0 { c.right(n - 1) } else { true } }
fn (c &Cursor) right(n int) bool { return c.left(n) }
fn (c &Cursor) peek() bool { return c.left(4) }',
		'type Cents = int
fn (a Cents) == (b Cents) bool { return int(a) == int(b) }
fn (c &Cursor) peek() bool { return Cents(c.pos) == Cents(1) }',
		'fn (c &Cursor) peek() !int { return if c.pos > 0 { c.pos } else { 3 } }',
	] {
		call := if declarations.contains('!int') {
			'_ := c.peek() or { 0 }'
		} else {
			'_ := c.peek()'
		}
		assert keeps_position(declarations, call, config)!, declarations
	}
}

// Each of these functions can change the position, or runs code that can.
fn test_calls_of_functions_that_can_write() {
	config := readers_config() or { return }
	for declarations in [
		// Written through the reference.
		'fn (c &Cursor) peek() bool { unsafe { c.pos = 3 } return true }',
		'fn (c &Cursor) peek() bool { unsafe { c.pos++ } return true }',
		'fn (c &Cursor) peek() bool { p := &c.pos unsafe { *p = 3 } return true }',
		'fn (c &Cursor) peek() bool { mut other := unsafe { c } other.pos = 3 return true }',
		// Written by something it calls.
		'fn C.change(voidptr) int
fn (c &Cursor) peek() bool { return C.change(c) == 0 }',
		'fn (mut c Cursor) next() bool { c.pos++ return true }
fn (c &Cursor) peek() bool { mut other := unsafe { c } return other.next() }',
		'fn (c &Cursor) set() bool { unsafe { c.pos = 3 } return true }
fn (c &Cursor) peek() bool { return c.set() }',
		'fn (c &Cursor) peek() bool { f := fn [c] () { unsafe { c.pos = 3 } } f() return true }',
		'fn (c &Cursor) peek() bool { spawn change(c) return true }
fn change(c &Cursor) { unsafe { c.pos = 3 } }',
		'fn (c &Cursor) peek() bool { defer { unsafe { c.pos = 3 } } return true }',
		// Any function can be behind a field, a constant or an interface.
		'struct Hook { run fn (&Cursor) bool = change }
fn change(c &Cursor) bool { unsafe { c.pos = 3 } return true }
fn (c &Cursor) peek() bool { hook := Hook{} return hook.run(c) }',
		'interface Runner { run(c &Cursor) bool }
struct Quiet {}
fn (q Quiet) run(c &Cursor) bool { return true }
fn look(r Runner, c &Cursor) bool { return r.run(c) }
fn (c &Cursor) peek() bool { return look(Quiet{}, c) }',
		'const run = change
fn change(c &Cursor) bool { unsafe { c.pos = 3 } return true }
fn (c &Cursor) peek() bool { return run(c) }',
		// An overloaded operator and a `str` method are code too.
		'struct Money { c &Cursor }
fn (a Money) == (b Money) bool { unsafe { a.c.pos = 3 } return true }
fn (c &Cursor) same(a Money, b Money) bool { return a == b }
fn (c &Cursor) peek() bool { return c.same(Money{ c: c }, Money{ c: c }) }',
		'fn C.change(int) int
type Bits = int
fn (a Bits) | (b Bits) Bits { C.change(int(a)) return b }
fn (c &Cursor) peek() bool { return int(Bits(c.pos) | Bits(1)) == 1 }',
		'struct Money { c &Cursor }
fn (a Money) str() string { unsafe { a.c.pos = 3 } return "" }
fn (c &Cursor) peek() bool { m := Money{ c: c } return "\${m}".len == 0 }',
		// Two functions that call each other, where one writes.
		'fn (c &Cursor) left(n int) bool { return if n > 0 { c.right(n - 1) } else { true } }
fn (c &Cursor) right(n int) bool { unsafe { c.pos = 3 } return c.left(n) }
fn (c &Cursor) peek() bool { return c.left(4) }',
	] {
		assert !keeps_position(declarations, '_ := c.peek()', config)!, declarations
	}
	// The result can point into the argument, and is written later.
	assert !keeps_position('fn (c &Cursor) peek() &int { return unsafe { &c.pos } }', 'p := c.peek() unsafe { *p = 3 }',
		config)!
	// A plain `mut` method next to one that only reads.
	assert !keeps_position('fn (mut c Cursor) next() bool { c.pos++ return true }', '_ := c.next()',
		config)!
}

// A pointer that an earlier call kept is not written by a function that only reads.
fn test_goals_in_arguments_remain() {
	config := readers_config() or { return }
	source := cursor_source + 'fn (c &Cursor) at(i int) bool { return c.pos == i }
fn caller(c &Cursor, i int) bool { return c.at(c.items[i]) }
'
	program := program_of(source, 64)!
	assert program.skipped.len == 0, program.skipped.str()
	goals := program.obligations.filter(it.function_name == 'caller')
	assert goals.any(it.description.contains('element index is in bounds')
		&& check(it, config)!.status == .disproved), goals.map(it.description).str()
}
