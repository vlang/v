module verify

import os

// Facts about the start of any iteration: the comparisons that the previous one passed, the
// sign of accumulators, and the exact predicates of bytes.

fn guards_config() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return none
	}
	return SolverConfig{ kind: kind, executable: solver, timeout_ms: 20000 }
}

const byte_methods = SourceFile{
	file:            'builtin/bytes.v'
	module_name:     'builtin'
	signatures_only: true
	source:          'module builtin
pub fn (c u8) is_digit() bool { return false }
pub fn (c u8) is_letter() bool { return false }
'
}

fn guards_program(source string, bits int) !Program {
	program := generate_sources([byte_methods, SourceFile{
		file:        'main.v'
		module_name: 'main'
		source:      source
	}], bits)!
	assert program.skipped.len == 0, program.skipped.str()
	return program
}

fn unproved(program Program, name string, config SolverConfig) ![]string {
	mut left := []string{}
	for goal in program.obligations {
		if goal.function_name == name && check(goal, config)!.status != .proved {
			left << goal.description
		}
	}
	return left
}

fn test_the_byte_classes_are_those_of_builtin() {
	functions := {
		'is_space':     fn (c u8) bool {
			return c.is_space()
		}
		'is_digit':     fn (c u8) bool {
			return c.is_digit()
		}
		'is_hex_digit': fn (c u8) bool {
			return c.is_hex_digit()
		}
		'is_oct_digit': fn (c u8) bool {
			return c.is_oct_digit()
		}
		'is_bin_digit': fn (c u8) bool {
			return c.is_bin_digit()
		}
		'is_letter':    fn (c u8) bool {
			return c.is_letter()
		}
		'is_alnum':     fn (c u8) bool {
			return c.is_alnum()
		}
		'is_capital':   fn (c u8) bool {
			return c.is_capital()
		}
	}
	assert functions.len == byte_class_ranges.len
	for name, ranges in byte_class_ranges {
		expected := functions[name] or { panic(name) }
		for i in 0 .. 256 {
			c := u8(i)
			assert ranges.any(c >= it[0] && c <= it[1]) == expected(c), '${name} ${i}'
		}
	}
}

fn test_byte_predicates_are_exact() ! {
	config := guards_config() or { return }
	program := guards_program('fn digit(c u8) {
	if c.is_digit() { assert c >= 48 && c <= 57 }
}
fn complete(c u8) {
	if !c.is_digit() { assert c < 48 || c > 57 }
}
fn wrong(c u8) {
	if c.is_letter() { assert c >= 97 }
}
',
		64)!
	assert unproved(program, 'digit', config)! == []
	assert unproved(program, 'complete', config)! == []
	assert unproved(program, 'wrong', config)!.len == 1
}

fn test_a_bounded_number_does_not_overflow() ! {
	config := guards_config() or { return }
	program := guards_program('fn bounded(text string) i64 {
	mut line := i64(0)
	for c in text {
		if !c.is_digit() { return -1 }
		line = line * 10 + i64(c - `0`)
		if line > 2147483647 { return -1 }
	}
	assert line >= 0 && line <= 2147483647
	return line
}
fn after_checks(args string) i64 {
	mut end := 0
	for end < args.len && args[end] != 32 { end++ }
	number := args[..end]
	if number.len == 0 { return -1 }
	mut line := i64(0)
	for c in number {
		if !c.is_digit() { return -1 }
		line = line * 10 + i64(c - `0`)
		if line > 2147483647 { return -1 }
	}
	return line
}
fn either(text string, most int) int {
	mut n := 0
	mut i := 0
	for i < text.len {
		c := text[i]
		i++
		if !c.is_digit() { break }
		n = n * 10 + int(c - `0`)
		if n > 1000 || i > most { break }
	}
	return n
}
fn unbounded(text string) i64 {
	mut line := i64(0)
	for c in text {
		if !c.is_digit() { return -1 }
		line = line * 10 + i64(c - `0`)
	}
	return line
}
',
		64)!
	assert unproved(program, 'bounded', config)! == []
	assert unproved(program, 'either', config)! == []
	assert unproved(program, 'after_checks', config)! == []
	// No chain of 64 products.
	assert program.obligations.filter(it.function_name == 'after_checks').len < 20
	assert unproved(program, 'unbounded', config)!.len > 0
}

fn test_a_guard_that_iterations_can_avoid_gives_no_bound() ! {
	config := guards_config() or { return }
	program := guards_program('fn written_after(n int) {
	mut k := 0
	for _ in 0 .. n {
		for _ in 0 .. n {
			if k > 10 { return }
			k += 5
		}
		assert k <= 10
	}
}
fn skipped(n int) {
	mut k := 0
	for i in 0 .. n {
		k += 5
		if i >= 3 { continue }
		if k > 100 { return }
	}
	assert k <= 100
}
fn moving(n int) {
	mut k := 0
	mut most := 100
	for i in 0 .. n {
		k += 5
		if k > most { return }
		most += 100
	}
	assert k <= 100
}
fn first_value(n int, start int) {
	mut k := start
	for i in 0 .. n {
		k = i
		if k > 100 { return }
	}
	assert k <= 100
}
fn stays(n int) {
	mut k := 7
	for i in 0 .. n {
		k = i
		if k > 100 { return }
	}
	assert k <= 100
}
fn negative(text string) {
	mut k := 0
	for c in text { k = k * 2 - int(c) }
	assert k >= 0
}
fn narrow(text string) {
	mut k := i8(0)
	for c in text { k = i8(c) }
	assert k >= 0
}
',
		64)!
	for name in ['written_after', 'skipped', 'moving', 'first_value', 'negative', 'narrow'] {
		left := unproved(program, name, config)!
		assert left.any(it.starts_with('assertion')), '${name}: ${left}'
		assert !left.any(it.contains('goes on without') || it.contains('above zero')), name
	}
	assert unproved(program, 'stays', config)! == []
}

fn test_an_array_constant_keeps_its_length() ! {
	config := guards_config() or { return }
	program := generate_sources([
		SourceFile{
			file:        'store.v'
			module_name: 'store'
			source:      'module store
pub const names = load()
fn load() []string { return []string{} }
pub fn effect() { C.changes() }
fn C.changes()
'
		},
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			imports:     {
				'store': 'store'
			}
			source:      'module main
import store
struct Box {
mut:
	names []string
}
fn show(s string) {}
fn steady(n int) {
	first := store.names.len
	store.effect()
	for _ in 0 .. n { for _ in 0 .. n { store.effect() } }
	assert store.names.len == first
	if first == 2 { show(store.names[1]) }
}
fn outside() {
	if store.names.len == 2 { show(store.names[2]) }
}
fn field(mut store_ Box) {
	first := store_.names.len
	store.effect()
	assert store_.names.len == first
}
'
		},
	], 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.obligations.any(it.function_name == 'steady'
		&& it.description.starts_with('element index'))
	assert unproved(program, 'steady', config)! == []
	outside := unproved(program, 'outside', config)!
	assert outside.len == 1, outside.str()
	assert unproved(program, 'field', config)!.any(it.starts_with('assertion'))
}

fn test_a_counter_stops_at_the_bound_of_its_condition() ! {
	config := guards_config() or { return }
	program := guards_program('fn word(text string) string {
	mut i := 0
	for i < text.len && text[i] != 32 && text[i] != 9 { i++ }
	assert i >= 0 && i <= text.len
	return text[..i]
}
fn from(text string, start int) int {
	mut i := start
	for i < text.len { i++ }
	assert i <= text.len
	return i
}
fn twice(text string) int {
	mut i := 0
	for i < text.len {
		i++
		if text.len > 50 { i++ }
	}
	assert i <= text.len
	return i
}
fn moving(n int) int {
	mut i := 0
	mut most := n
	for i < most {
		i++
		most -= 3
	}
	assert i <= most
	return i
}
fn grows(mut out []int, n int) {
	mut i := 0
	for i < out.len {
		i++
		if i < n { out.delete_last() }
	}
	assert i <= out.len
}
fn either(a int, b int) int {
	mut i := 0
	for i < a || i < b { i++ }
	assert i <= a
	return i
}
',
		64)!
	assert unproved(program, 'word', config)! == []
	for name in ['from', 'twice', 'moving', 'grows', 'either'] {
		left := unproved(program, name, config)!
		assert left.any(it.starts_with('assertion')), '${name}: ${left}'
		assert !left.any(it.contains('past the bound')), name
	}
}
