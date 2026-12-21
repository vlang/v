module verify

import os

// Results, array elements and option or result payloads of unmodeled types
// are opaque: they can be produced, stored and passed on, but not read.

const opaque_signatures = SourceFile{
	file:            'builtin/opaque_signatures.v'
	module_name:     'builtin'
	signatures_only: true
	source:          'module builtin
pub fn (x int) str() string { return "" }
pub fn (c rune) to_upper() rune { return c }
pub fn (b []u8) bytestr() string { return "" }
pub fn read_text(path string) !string { return "" }
pub fn open_handle(n int) ?Handle { return none }
'
}

fn opaque_program(source string) !Program {
	return generate_sources([opaque_signatures, SourceFile{
		file:        'main.v'
		module_name: 'main'
		source:      source
	}], 64)!
}

fn opaque_skip_reason(program Program, name string) string {
	for skipped in program.skipped {
		if skipped.function_name == name { return skipped.reason }
	}
	return ''
}

fn test_unmodeled_results_are_opaque_values() ! {
	program := opaque_program('fn C.make_handle(n int) Handle
fn build(n int) Handle {
	assert n >= 0
	return C.make_handle(n)
}
fn wrap(h Handle) Handle { return h }
fn use(n int) int {
	h := build(n)
	other := wrap(h)
	return n
}
fn reads(n int) bool {
	h := build(n)
	return h == h
}
')!
	// A comparison of two unmodeled values is an unknown Boolean.
	for name in ['build', 'wrap', 'use', 'reads'] {
		assert opaque_skip_reason(program, name) == '', name
	}
	assert program.obligations.any(it.function_name == 'build' && it.description.contains('assert'))
}

fn test_arrays_of_unmodeled_elements_track_their_length() ! {
	program := opaque_program('fn count(xs []string) int {
	mut n := 0
	for x in xs {
		n++
	}
	return n
}
fn at(xs []string, i int) {
	x := xs[i]
}
fn collect() []string {
	mut out := []string{}
	for i in 0 .. 3 {
		out << i.str()
	}
	return out
}
fn first(xs []string) string { return xs[0] }
')!
	assert program.skipped.len == 0, program.skipped.str()
	// An element of `[]string` is a fresh string.
	assert program.obligations.any(it.function_name == 'first' && it.description.contains('in bounds'))
	assert program.obligations.any(it.function_name == 'at' && it.description.contains('in bounds'))
	// No element of an opaque array is ever given an SMT value.
	assert program.obligations.all(!it.inputs.any(it.type_name == 'unmodeled value'))
}

fn test_options_and_results_without_modeled_payloads() ! {
	program := opaque_program('fn check(n int) ! {
	if n < 0 {
		return error("negative")
	}
}
fn twice(n int) !int {
	check(n)!
	return n * 2
}
fn tolerant(n int) int {
	check(n) or { return 0 }
	return n
}
fn size(path string) !int {
	text := read_text(path)!
	return text.len
}
fn size_or(path string) int {
	text := read_text(path) or { "none" }
	return text.len
}
fn handle(n int) ?Handle {
	h := open_handle(n)?
	return h
}
fn bad_fallback(n int) int {
	h := open_handle(n) or { 0 }
	return 0
}
')!
	assert program.skipped.len == 1, program.skipped.str()
	assert opaque_skip_reason(program, 'bad_fallback').contains('unmodeled fallback')
	assert program.obligations.any(it.function_name == 'twice' && it.description.contains('multiplication'))
}

fn test_expanded_calls_without_payload_keep_their_fallthrough_path() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		eprintln('Skipping fall-through solver checks with ${kind}')
		return
	}
	config := SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
	program := opaque_program('fn check(n int) ! {
	if n < 0 { return error("negative") }
}
fn twice(n int) !int {
	check(n)!
	return n * 2
}
struct Box { x int }
fn read(b &Box) { assert b.x == b.x }
fn after(x int) int {
	b := Box{ x: x }
	read(&b)
	return x + 1
}
')!
	// Reaching the end of `check` or `read` is a normal exit, so the goals
	// after the calls are reachable and can fail.
	for name in ['twice', 'after'] {
		goals := program.obligations.filter(it.function_name == name
			&& (it.description.contains('multiplication') || it.description.contains('addition')))
		assert goals.len == 1, name
		assert check(goals[0], config)!.status == .disproved, name
	}
}

// A `rune` is a `u32` in the model; its methods still resolve.
fn test_methods_of_runes() ! {
	program := opaque_program('fn up(c rune) rune {
	return c.to_upper()
}
')!
	assert opaque_skip_reason(program, 'up') == ''
}

// A local array has no declared type name; methods of `[]u8` are found by its
// element type.
fn test_methods_of_local_byte_arrays() ! {
	program := opaque_program('fn text() string {
	buf := [u8(97), 98]
	return buf.bytestr()
}
')!
	assert opaque_skip_reason(program, 'text') == ''
}

// The payload of an unknown fallible call keeps its declared type, so its
// methods resolve, and `return c.read()` forwards their failure.
fn test_fallible_results_keep_their_type() ! {
	program := generate_sources([
		SourceFile{
			file:            'main/conn_signatures.v'
			module_name:     'main'
			signatures_only: true
			source:          'module main
pub fn acquire() !&Conn { return error("") }
'
		},
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			source:      'struct Conn {
	n int
}
fn (c &Conn) read() !int {
	return c.n
}
fn run() !int {
	c := acquire()!
	return c.read()
}
'
		},
	], 64)!
	assert opaque_skip_reason(program, 'run') == ''
}
