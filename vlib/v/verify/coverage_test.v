module verify

import os

// These tests cover declarations that verification used to skip as a whole
// even though their unsupported parts do not affect the checked obligations.

fn skip_reason(program Program, name string) string {
	for skipped in program.skipped {
		if skipped.function_name == name { return skipped.reason }
	}
	return ''
}

fn test_toolchain_directives_and_neutral_attributes_keep_a_module_checked() ! {
	program := generate_partial('toolchain.c.v', '@[has_globals]
module main
#include <stdio.h>
#flag -lm
#flag linux -DGC_THREADS -I/usr/include
@[manualfree; markused]
fn f(x int) { assert x == x }
@[unsafe]
fn g(x int) { assert x == x }
', 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.functions == 2
	// A lowercase macro can rename a V-generated local or function.
	renamed := generate_partial('renamed.c.v', '#flag -Dx=y\nfn f(x int) { assert x == x }', 64)!
	assert skip_reason(renamed, 'f').contains('macro')
	forced := generate_partial('forced.c.v', '#flag -include config.h\nfn f(x int) { assert x == x }',
		64)!
	assert skip_reason(forced, 'f') != ''
	conditional := generate_partial('conditional_attribute.v', '@[if trace ?]\nfn f() { assert true }',
		64)!
	assert conditional.functions == 1, conditional.skipped.str()
}

fn test_rune_literals_compare_and_match_as_character_constants() ! {
	program := generate_partial('runes.v', r'fn is_digit(c u8) bool { return c >= `0` && c <= `9` }
fn is_space(r rune) bool { return r == ` ` || r == `\n` || r == `\t` }
fn kind(c u8) int {
	return match c {
		`a`, `b` { 1 }
		`\\` { 2 }
		else { 0 }
	}
}
fn wide() bool { return `é` == `é` }
fn shifted(r rune) rune { return `a` << 1 }
', 64)!
	assert program.functions == 3, program.skipped.str()
	assert skip_reason(program, 'wide').contains('ASCII')
	assert skip_reason(program, 'shifted').contains('rune')
}

fn test_unmodeled_parameters_are_checked_until_they_are_read() ! {
	program := generate_partial('opaque.v', 'fn scale(names map[string]int, x i32) i32 { assert x < 1000; return x }
fn forward(names map[string]int, x i32) i32 { return scale(names, x) }
fn reads(names map[string]int) int { return names.len }
fn rebuilds(x i32) i32 { return scale(map[string]int{}, x) }
', 64)!
	assert program.functions == 4, program.skipped.str()
	assert program.obligations.any(it.function_name == 'scale')
	assert skip_reason(program, 'forward') == ''
	// The length of an unmodeled map is a fresh nonnegative int.
	assert skip_reason(program, 'reads') == ''
	// A map literal becomes an unmodeled value for such a parameter.
	assert skip_reason(program, 'rebuilds') == ''
}

fn test_struct_fields_of_unmodeled_types_are_opaque() ! {
	program := generate_partial('fields.v', "struct Item {
	name  []string
	tags  []string
	count int
}
fn count(item Item) int { return item.count }
fn make(n int) Item { return Item{ count: n } }
fn name(item Item) bool { return item.name.len > 0 }
fn named() Item { return Item{ name: ['x'] } }
", 64)!
	assert program.functions == 4, program.skipped.str()
	// Reads of `len` are fresh values; the field's elements stay unmodeled,
	// and a literal `['x']` stored in it is checked and forgotten.
	assert skip_reason(program, 'name') == ''
	assert skip_reason(program, 'named') == ''
}

fn test_mut_parameters_are_mutable_locals_of_the_callee() ! {
	program := generate_partial('mutation.v', 'struct Counter {
mut:
	n    int
	name string
}
fn (mut c Counter) bump() { c.n++ }
fn clear(mut buf []u8) {
	for i in 0 .. buf.len {
		buf[i] = 0
	}
	buf << 1
}
fn grow(mut buf []u8) {
	for i in 0 .. buf.len {
		buf << u8(i)
	}
}
fn inc(mut x int) { x += 1 }
fn swap(mut a int, mut b int) { a, b = b, a }
fn same(mut a []u8, b []u8) { a[0] = 1 }
fn caller() { mut c := Counter{}; c.bump() }
', 64)!
	assert program.functions == 7, program.skipped.str()
	assert program.obligations.any(it.function_name == 'Counter.bump'
		&& it.description.contains('c.n++'))
	assert program.obligations.any(it.function_name == 'inc')
	assert program.obligations.any(it.function_name == 'clear')
	// V reads `buf.len` again on every iteration, so `grow` never stops: the
	// expansion goal is generated and cannot hold.
	assert program.obligations.any(it.function_name == 'grow'
		&& it.description.starts_with('symbolic loop expansion is sufficient'))
	// Both parameters can name the same memory, see `unknown_code_test.v`.
	assert skip_reason(program, 'swap') == ''
	assert skip_reason(program, 'same') == ''
	// The caller's `c` gets a fresh value after the call.
	assert skip_reason(program, 'caller') == ''
}

fn test_field_increments_are_havocked_by_invariant_loops() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		eprintln('Skipping field increment loop test with ${kind}')
		return
	}
	program := generate_partial('field_loop.v', "struct Counter {
mut:
	n int
}
fn count(limit int) {
	mut c := Counter{}
	for c.n < limit {
		assert c.n >= 0, 'invariant'
		c.n++
	}
	assert c.n == 0
}
", 64)!
	assert program.skipped.len == 0, program.skipped.str()
	final := program.obligations.filter(it.description.contains('c.n == 0'))
	assert final.len == 1
	// The loop may have run, so the initial value is no longer known.
	result := check(final[0], SolverConfig{ kind: kind, executable: solver, timeout_ms: 5000 })!
	assert result.status == .disproved
}

fn test_declarations_in_top_level_conditionals_are_checked_in_every_branch() ! {
	program := generate_partial('platform.v', r'$if linux {
fn width() int ensures result > 0 { return 1 }
} $else {
fn width() int ensures result > 0 { return 2 }
}
fn total() int { return width() + 1 }
', 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.functions == 3
	total := program.obligations.filter(it.function_name == 'total')
	assert total.len > 0
	assert total[0].dependencies.len == 2
	assert total[0].dependencies.all(it.starts_with('width@platform.v:'))
}

fn test_operator_overloads_escaped_names_and_scalar_receivers_are_checked() ! {
	program := generate_partial('methods.v', r'struct P {
	x int
}
fn (a P) == (b P) bool { return a.x == b.x }
fn @union(x int) int { return x }
fn (s string) starts_with_a() bool { return s.len > 0 && s[0] == `a` }
fn (n int) twice() int { return n * 2 }
', 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.functions == 4
	assert program.obligations.any(it.function_name == 'int.twice')
}
