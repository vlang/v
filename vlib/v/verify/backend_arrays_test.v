module verify

import os

// `$if @BACKEND`, addresses passed to C, element writes into array fields and
// arrays of floats.

const backend_arrays_source = 'fn C.fill_lanes(dst &i8, n int)
struct Mask {
mut:
	values [4]i8
}
struct V4 {
mut:
	values [4]f32
}
fn and(m Mask, o Mask) Mask {
	mut r := Mask{}
	$if @BACKEND == "c" {
		for i in 0 .. 4 {
			r.values[i] = m.values[i] & o.values[i]
		}
	} $else {
		assert false
	}
	return r
}
fn other() {
	$if @BACKEND != "c" {
		assert false
	}
}
fn filled() i8 {
	mut r := Mask{}
	r.values[1] = 5
	C.fill_lanes(&r.values[0], 4)
	assert r.values[1] == 5
	return r.values[0]
}
fn kept() i8 {
	mut r := Mask{}
	mut other := Mask{}
	other.values[1] = 5
	C.fill_lanes(&r.values[0], 4)
	assert other.values[1] == 5
	return r.values[0]
}
fn forward(out &i8) { C.fill_lanes(out, 4) }
fn forwarded() i8 {
	mut r := Mask{}
	r.values[1] = 5
	forward(&r.values[0])
	assert r.values[1] == 5
	return r.values[0]
}
fn forwarded_local() i8 {
	mut x := i8(5)
	forward(&x)
	assert x == 5
	return x
}
fn out_of_bounds(i int) {
	mut r := Mask{}
	r.values[i] = 1
}
fn add(a V4, b V4) V4 {
	mut r := V4{}
	for i in 0 .. 4 {
		r.values[i] = a.values[i] + b.values[i]
	}
	return r
}
'

fn test_backend_addresses_field_elements_and_float_arrays() ! {
	program := generate_partial('backend_arrays.c.v', backend_arrays_source, 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.obligations.any(it.function_name == 'out_of_bounds'
		&& it.description.contains('in bounds'))
	// The `$else` branches for other backends are not translated.
	assert !program.obligations.any(it.description.contains('assert false'))
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		eprintln('Skipping backend and array solver checks with ${kind}')
		return
	}
	config := SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
	for name, expected in {
		// C may write anywhere in the struct whose field address it received.
		'filled':          Status.disproved
		// An immutable V reference can still reach C code that writes it.
		'forwarded':       Status.disproved
		'forwarded_local': Status.disproved
		'kept':            Status.proved
		'out_of_bounds':   Status.disproved
	} {
		kind_of_goal := if name == 'out_of_bounds' { 'element index' } else { 'assertion' }
		goals := program.obligations.filter(it.function_name == name
			&& it.description.starts_with(kind_of_goal))
		assert goals.len == 1, name
		assert check(goals[0], config)!.status == expected, name
	}
}
