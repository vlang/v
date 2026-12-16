module types

import os
import v.parser
import v.pref

fn void_array_errors(name string, source string) []TypeError {
	path := os.join_path(os.vtmp_dir(), 'void_array_${name}_${os.getpid()}.v')
	os.write_file(path, source) or { panic(err) }
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	defer { a.free_parents() }
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	return tc.errors
}

fn test_array_initializers_reject_void_elements() {
	for i, typ in ['[]void', '[2]void', '[][]void', '[][2]void', '[2][]void', '[2][2]void'] {
		errors := void_array_errors('direct_${i}', 'fn main() { values := ${typ}{}; _ = values }')
		assert errors.any(it.msg == 'invalid void array element type'), '${typ}: ${errors}'
	}
}

fn test_array_initializers_reject_aliased_void_elements() {
	for i, typ in ['[]Empty', '[2]Empty', '[]EmptyArray', '[2]EmptyArray'] {
		errors := void_array_errors('alias_${i}', 'type Empty = void
type EmptyArray = []Empty
fn main() { values := ${typ}{}; _ = values }
')
		assert errors.any(it.msg == 'invalid void array element type'), '${typ}: ${errors}'
	}
}

fn test_array_initializers_accept_pointer_and_function_elements() {
	errors := void_array_errors('valid', 'type Action = fn ()
fn noop() {}
fn main() {
    pointers := []voidptr{len: 2, init: unsafe { nil }}
    fixed_pointers := [2]voidptr{init: unsafe { nil }}
    functions := []Action{len: 2, init: noop}
    fixed_functions := [2]Action{init: noop}
    nested := [2][]voidptr{}
    _ = pointers
    _ = fixed_pointers
    _ = functions
    _ = fixed_functions
    _ = nested
}
')
	assert errors.len == 0, errors.str()
}

fn test_array_alias_initializers_reject_void_elements() {
	for i, typ in ['[]void', '[2]void', '[][2]void', '[2][]void'] {
		errors := void_array_errors('constructor_${i}', 'type Empty = ${typ}
fn main() { values := Empty{}; _ = values }
')
		assert errors.any(it.msg == 'invalid void array element type'), '${typ}: ${errors}'
	}
}

fn test_array_initializers_accept_generic_value_elements() {
	errors := void_array_errors('generic', 'fn empty[T]() []T { return []T{} }
fn fixed[T]() [2]T { return [2]T{} }
fn main() {
    _ = empty[int]()
    _ = fixed[int]()
}
')
	assert errors.len == 0, errors.str()
}
