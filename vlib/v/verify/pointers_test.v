module verify

import os

// Generic results inferred from a typed argument, and pointer comparisons,
// casts and arithmetic on unmodeled pointers.

fn pointers_config() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return none
	}
	return SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
}

fn pointer_statuses(program Program, name string, config SolverConfig) ![]Status {
	mut result := []Status{}
	for goal in program.obligations.filter(it.function_name == name
		&& it.description.starts_with('assertion')) {
		result << check(goal, config)!.status
	}
	return result
}

fn pointer_program(main_source string) !Program {
	return generate_sources([
		SourceFile{
			file:        'm/m.v'
			module_name: 'm'
			source:      'module m
pub fn same[T](a T) T {
	return a
}
pub fn pick[T](a T, b T) T {
	return b
}
pub fn first[T](b []T, a T) T {
	return b[0]
}
pub struct Box[T] {
pub:
	v T
}
pub fn (b Box[T]) pick(a T) T {
	return b.v
}
'
		},
		SourceFile{
			file:        'main.c.v'
			module_name: 'main'
			imports:     {
				'm': 'm'
			}
			source:      'import m\n' + main_source
		},
	], 64)!
}

fn test_generic_results_take_the_type_of_a_typed_argument() ! {
	config := pointers_config() or { return }
	program := pointer_program('struct Node {
	n int
}
fn check(x i8, node &Node, p voidptr) {
	r := m.same(x)
	assert r <= 127
	if node == 0 || p != 0 {
		return
	}
	a := u64(p)
	_ := a
}
')!
	assert program.skipped.all(it.function_name != 'check'), program.skipped.str()
	assert pointer_statuses(program, 'check', config)! == [Status.proved]
}

fn test_untyped_literals_and_pointer_writes_are_not_trusted() ! {
	config := pointers_config() or { return }
	for label, source in {
		'literal argument':      'fn check(x i8) {
	r := m.pick(1000, x)
	assert r <= 127
}
'
		'type from an array':    'fn check(x i8) {
	r := m.first([1000], x)
	assert r <= 127
}
'
		'type from a receiver':  'fn check(x i8) {
	b := m.Box[int]{
		v: 1000
	}
	r := b.pick(x)
	assert r <= 127
}
'
		'explicit type':         'fn check(x i8) {
	r := m.pick[int](x, 1000)
	assert r <= 127
}
'
		'struct references':     'struct S {
	arr []int
}
fn (a S) == (b S) bool {
	mut x := unsafe { a.arr }
	x[0] = 9
	return true
}
fn check(pa voidptr, pb voidptr, mut arr []int) {
	if arr.len == 0 {
		return
	}
	before := arr[0]
	_ := unsafe { &S(pa) == &S(pb) }
	assert arr[0] == before
}
'
		'write through offset':  'fn C.memset(voidptr, int, usize) voidptr
fn check() {
	mut b := [u8(1), 2]
	unsafe { C.memset(&u8(b.data) + 1, 0, 1) }
	assert b[1] == 2
}
'
		'write through a local': 'fn C.memset(voidptr, int, usize) voidptr
fn check(s string) {
	if s.len < 2 {
		return
	}
	x := s[1]
	p := unsafe { s.str + 1 }
	unsafe { C.memset(p, 0, 1) }
	assert s[1] == x
}
'
	} {
		program := pointer_program(source)!
		for status in pointer_statuses(program, 'check', config)! {
			assert status != .proved, label
		}
	}
}
