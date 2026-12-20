module verify

import os

const generic_choice = 'fn choose[T](a T, b T, first bool) T {
	if first { return a }
	return b
}'

const interface_source = 'interface HasValue {
	value int
}
interface Getter {
	get() int
}
struct Item {
	value int
}
fn (item Item) get() int { return item.value }
fn read(item HasValue) int { return item.value }
fn check(n int) {
	item := Item{value: n}
	view := HasValue(item)
	getter := Getter(item)
	assert read(item) == n
	assert view.value == n
	assert getter.get() == n
}'

fn test_cross_module_specialization_keeps_dependency() ! {
	source := 'module client
		import helpers as h
		fn usage(x int) { assert h.choose[int](x, 0, true) == x }'
	imports := source_imports('caller.v', source)!
	assert imports[0].functions == ['choose']
	program := generate_sources([
		SourceFile{
			file:        'caller.v'
			module_name: 'client'
			source:      source
			imports:     {
				'h': 'helpers'
			}
		},
		SourceFile{
			file:          'library.v'
			module_name:   'helpers'
			source:        'module helpers\npub ' + generic_choice
			is_dependency: true
		},
	], 64)!
	assert program.functions == 2, program.skipped.str()
	assert program.selected_functions == 1
	assert program.obligations.last().dependencies == ['helpers.choose']
}

fn test_cross_module_specializations_ignore_unreachable_calls() ! {
	source := 'module client
		import helpers as h
		fn usage(x int) { assert h.identity[int](x) == x }
		fn blocked[A, B](_ A, b B) { h.unused() }'
	library := 'module helpers
		pub fn identity[T](x T) T { assert x == x; return x }
		pub fn unused() { assert identity[f64](1.0) == 1.0 }'
	for include_float in [false, true] {
		extra := if include_float { '\nfn use_float() { h.unused() }' } else { '' }
		program := generate_sources([
			SourceFile{
				file:        'caller.v'
				module_name: 'client'
				source:      source + extra
				imports:     {
					'h': 'helpers'
				}
			},
			SourceFile{
				file:          'library.v'
				module_name:   'helpers'
				source:        library
				is_dependency: true
			},
		], 64)!
		assert program.skipped.len == 1, program.skipped.str()
		assert program.skipped[0].function_name == 'client.blocked'
		expected_functions := if include_float { 4 } else { 2 }
		assert program.functions == expected_functions, program.skipped.str()
		mut types := []string{}
		for goal in program.obligations {
			if goal.function_name == 'helpers.identity' {
				types << goal.inputs[0].type_name
			}
		}
		assert 'int' in types, types.str()
		assert ('f64' in types) == include_float, types.str()
		expected_types := if include_float { 2 } else { 1 }
		assert types.len == expected_types, types.str()
	}
}

fn test_float_call_counterexample_labels_include_call_site() ! {
	source := 'fn value() f64 { return 0.0 }
fn check() {
	a := value()
	b := value()
	assert a == b
}'
	program := generate('float_calls.v', source, 64)!
	inputs := program.obligations.last().inputs
	assert inputs.len == 2
	assert inputs[0].name.starts_with('result of value at 3:'), inputs[0].name
	assert inputs[1].name.starts_with('result of value at 4:'), inputs[1].name
	assert inputs[0].type_name == 'f64'
	assert inputs[1].type_name == 'f64'
}

fn test_unsupported_specializations_and_interfaces_are_rejected() {
	for source in [
		generic_choice + '\nfn f() { assert choose(1, 2, true) == 1 }',
		generic_choice + '\nfn f() { assert choose[int](true, false, true) }',
		'fn f[T](x T) T { return f[T](x) }',
		'interface Getter { get() int }\nfn f(x Getter) int { return x.get() }',
		'interface Named { mut: name int }\nfn f() { assert true }',
		'interface Getter { get() int }\nstruct Item { x int }\nfn f() { x := Getter(Item{}) }',
		'interface Read { x int }\nstruct Item { x bool }\nfn f() { x := Read(Item{}) }',
		'interface Read { x int }\nstruct Item { x int }\nfn f() { mut x := Item{}; y := Read(x) }',
		'fn f(x f32, y f64) { assert x == y }',
		'fn f(x f64) { assert int(x) == 1 }',
		'fn f() { assert 1e999 > 0.0 }',
	] {
		_ := generate('unsupported.v', source, 64) or { continue }
		assert false, source
	}
}

fn test_specializations_interfaces_and_float_proofs() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	path := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		eprintln('Skipping specialization solver tests: install ${kind}')
		return
	}
	mut solver := new_solver(SolverConfig{ kind: kind, executable: path, timeout_ms: 5000 })!
	for bits in [32, 64] {
		for source in [
			generic_choice + '\nfn check(x int) {
				assert choose[int](x, 0, true) == x
				assert !choose[bool](true, false, false)
				assert choose[f64](0.5, 2.5, false) == 2.5
			}',
			interface_source,
			'fn neg(x f64) f64 requires x == x ensures result == -x { return -x }
			fn f() { assert neg(1.25) == -1.25 }',
			'fn f(x f32) {
				assert -0.0 == 0.0
				assert x != x || -(-x) == x
				assert f32(16777216.0) + f32(1.0) == f32(16777216.0)
				assert (4.0 * 1.5 - 2.0) / 2.0 == 2.0
				assert f64(f32(0.25)) == 0.25
			}',
			'fn f(a []int, x f64) { assert a.len >= 0 && !(x < x) }',
		] {
			program := generate('proof.v', source, bits)!
			assert program.obligations.len > 0
			for goal in program.obligations {
				res := solver.check(goal)!
				assert res.status == .proved, '${goal.description}: ${res.detail}'
			}
		}
		for source in [
			'fn bad[T](x T) T { assert x == x; return x }
			fn f() { assert bad[int](0) == 0; assert bad[f32](f32(1.0)) == f32(1.0) }',
			interface_source.replace('getter.get() == n', 'getter.get() != n'),
			'fn f() { assert 0.1 + 0.2 == 0.3 }',
			'fn f(x f32) { assert x == x }',
			'fn f(x f64) { assert x == x }',
			'fn f(x f64) f64 { return 1.0 / x }',
		] {
			program := generate('counterexample.v', source, bits)!
			mut failed := false
			for goal in program.obligations {
				res := solver.check(goal)!
				if res.status != .disproved { continue }
				failed = true
				if source.starts_with('fn f(x f') {
					assert res.detail.contains('[0x'), res.detail
				}
			}
			assert failed, source
		}
	}
}

fn test_generic_functions_with_unmodeled_type_parameters_are_checked_once() ! {
	program := generate_partial('generic_once.v', 'fn first[T, U](a T, b U) T {
	return a
}
fn count[T](items []T) int {
	mut n := 0
	for _ in items {
		n++
	}
	assert n == items.len
	return n
}
type T = u8
fn wide[T](x T) T {
	return x
}
', 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.obligations.any(it.function_name == 'count' && it.description.starts_with('assertion'))
}

// Programs from a soundness audit of generic functions. Each listed function
// has an assertion that fails at run time for some instantiation.
const generic_audit_cases = {
	'receiver type parameter named like an alias': 'type T = u8
struct List[T] {
	x T
}
fn (l List[T]) get() T {
	return l.x
}
fn check(l List[int]) {
	r := l.get()
	assert r <= 255
}
'
	'array of a type parameter beside an array':   'fn check[T](mut items []T, a []i64) {
	if a.len < 1 || items.len < 2 {
		return
	}
	x := a[0]
	items[0] = items[1]
	assert a[0] == x
}
'
	'template with an inferred call':              'fn check[T](x T) T {
	assert x == x
	return x
}
fn a() {
	_ := check[int](1)
}
fn b(f f64) {
	_ := check(f)
}
'
	'template naming an alias of its parameter':   'type T = u8
fn check[T](x T) T {
	assert sizeof(T) == 1
	return x
}
fn a() {
	_ := check[int](5)
}
'
}

fn test_generic_type_parameters_never_resolve_or_alias_wrongly() ! {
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
	for label, source in generic_audit_cases {
		program := generate_partial('generic_audit.v', source, 64)!
		goals := program.obligations.filter(it.function_name == 'check'
			&& it.description.starts_with('assertion'))
		if goals.len == 0 { continue }
		mut proved := 0
		for goal in goals {
			if check(goal, config)!.status == .proved { proved++ }
		}
		assert proved < goals.len, label
	}
}
