module verify

import os

// Two `mut` parameters, or a `mut` and a reference parameter, are checked
// only when they cannot overlap in memory that both of them model.

fn test_mut_parameters_alias_only_through_contained_types() ! {
	program := generate_partial('mut_aliasing.v', 'struct Inner {
mut:
	x int
}
struct Outer {
mut:
	inner Inner
	n     int
}
struct Other {
mut:
	y u8
}
fn different(mut a Outer, mut b Other) { a.n = 1; b.y = 2 }
fn nested(mut a Outer, mut b Inner) { b.x = 1 }
fn same(mut a Outer, mut b Outer) { a.n = 1 }
fn scalar_ref(mut a Outer, r &int) { a.n = 1 }
fn byte_ref(mut a Outer, r &u8) { a.n = 1 }
fn arrays(mut a []u8, b []int) { if a.len > 0 { a[0] = 1 } }
fn same_arrays(mut a []u8, b []u8) { if a.len > 0 { a[0] = 1 } }
', 64)!
	checked := ['different', 'byte_ref', 'arrays']
	aliased := ['nested', 'same', 'scalar_ref', 'same_arrays']
	for name in checked {
		assert !program.skipped.any(it.function_name == name), name
	}
	for name in aliased {
		assert program.skipped.any(it.function_name == name && it.reason.contains('alias')), name
	}
}

fn test_array_loops_read_the_current_contents() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		eprintln('Skipping array loop solver checks with ${kind}')
		return
	}
	config := SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
	// The C call writes the array's buffer, which the next iteration reads.
	program := generate_partial('array_loop.c.v', 'fn C.zap_arr(a []int)
fn t() {
	b := [1, 2]
	for x in b {
		assert x != 7
		C.zap_arr(b)
	}
}
', 64)!
	goals := program.obligations.filter(it.function_name == 't'
		&& it.description.starts_with('assertion'))
	assert goals.len > 1
	mut refuted := false
	for goal in goals {
		if check(goal, config)!.status == .disproved { refuted = true }
	}
	assert refuted
}
