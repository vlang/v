module types

import os
import v.flat

fn check_static_c_receiver_fixture(root string, flags []string) os.Result {
	mut args := [@VEXE]
	$if linux && glibc ? {
		job := os.getenv('GITHUB_JOB')
		if job == 'sanitize-memory-clang' {
			args << ['-d', 'glibc']
		} else if job == 'sanitize-address-clang-without-gc' {
			args << '-glibc'
		}
	}
	return os.exec([...args, ...flags, '-check', root])
}

fn test_static_c_declarations_are_not_receiver_methods() {
	root := os.join_path(os.vtmp_dir(), 'v3_static_c_receivers_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'bridge'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'static_c_receivers' }\n")!
	os.write_file(os.join_path(root, 'bridge', 'counter.c.v'), 'module bridge
pub struct C.Counter { value int }
pub fn make() C.Counter { return C.Counter{} }
pub fn C.Counter.read(c C.Counter) int
')!
	os.write_file(os.join_path(root, 'local.c.v'), 'module main
struct C.LocalCounter { value int }
fn C.LocalCounter.read(c C.LocalCounter) int
')!
	path := os.join_path(root, 'main.c.v')
	os.write_file(path, 'module main
import bridge
fn main() {
	println(C.LocalCounter.read(C.LocalCounter{}))
	println(C.Counter.read(bridge.make()))
}
')!
	for flags in [[]string{}, ['-no-parallel']] {
		result := check_static_c_receiver_fixture(root, flags)
		assert result.exit_code == 0, result.output
	}
	// Use independent receiver types and file-local imports in the two scopes.
	invalid_cases := {
		'method_call':  'println(value.read())'
		'method_value': 'callback := value.read; println(callback())'
	}
	mut calls := []string{cap: invalid_cases.len * 2}
	for scope, initializer in {
		'local':    'C.LocalCounter{}'
		'imported': 'bridge.make()'
	} {
		imports := if scope == 'imported' { 'import bridge' } else { '' }
		for name, body in invalid_cases {
			probe := '${scope}_${name}'
			os.write_file(os.join_path(root, '${probe}.c.v'), 'module main
${imports}
fn ${probe}() { value := ${initializer}; ${body} }
')!
			calls << probe
		}
	}
	os.write_file(path, 'module main\nfn main() { ${calls.map(it + '()').join('; ')} }\n')!
	for flags in [[]string{}, ['-no-parallel']] {
		result := check_static_c_receiver_fixture(root, flags)
		assert result.exit_code != 0, result.output
		diagnostics := result.output.split_into_lines().filter(it.contains(': error: ')
			&& (it.contains('unknown function') || it.contains('unknown method')
				|| it.contains('unknown field')))
		for probe in calls {
			assert diagnostics.any(it.contains('${probe}.c.v:')), '${probe}: ${result.output}'
		}
	}
}

fn test_static_c_declarations_do_not_hide_actual_receiver_methods() {
	root := os.join_path(os.vtmp_dir(), 'v3_static_c_receiver_choices_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'bridge'))!
	os.mkdir_all(os.join_path(root, 'actual'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'static_c_receiver_choices' }\n")!
	os.write_file(os.join_path(root, 'bridge', 'counter.c.v'), 'module bridge
pub struct C.Counter { value int }
pub fn make() C.Counter { return C.Counter{} }
pub fn C.Counter.read(c C.Counter) int
pub struct C.LocalCounter { value int }
pub fn make_local() C.LocalCounter { return C.LocalCounter{} }
pub fn C.LocalCounter.read(c C.LocalCounter) int
')!
	os.write_file(os.join_path(root, 'actual', 'counter.c.v'), 'module actual
pub struct C.Counter { value int }
pub fn (c C.Counter) read() int { return 7 }
pub fn used() {}
')!
	os.write_file(os.join_path(root, 'main.c.v'), 'module main
import bridge
fn (c C.LocalCounter) read() int { return 8 }

fn main() {
 value := bridge.make_local()
 println(value.read())
 callback := value.read
 println(callback())
 check_imported()
}
')!
	os.write_file(os.join_path(root, 'imported.c.v'), 'module main
import actual
import bridge

fn check_imported() {
 actual.used()
 value := bridge.make()
 println(value.read())
 callback := value.read
 println(callback())
}
')!
	for flags in [[]string{}, ['-no-parallel']] {
		result := check_static_c_receiver_fixture(root, flags)
		assert result.exit_code == 0, result.output
	}
}

fn test_static_c_receiver_metadata_keeps_canonical_declaration_in_both_orders() {
	for imported_first in [false, true] {
		mut a := flat.FlatAst.new()
		mut declarations := []i32{}
		modules := if imported_first { ['bridge', 'main'] } else { ['main', 'bridge'] }
		for module_name in modules {
			declarations << i32(a.add_val(.module_decl, module_name))
			mut param := flat.Node{
				kind:  .param
				value: 'c'
				typ:   flat.source_type_id('C.Counter')
			}
			if module_name == 'main' {
				param.op = .dot
			}
			param_id := a.add_node(param)
			start := a.children.len
			a.children << param_id
			declarations << i32(a.add_node(flat.Node{
				kind:           if module_name == 'main' { .fn_decl } else { .c_fn_decl }
				value:          if module_name == 'main' {
					'C.Counter.read'
				} else {
					'Counter.read'
				}
				typ:            flat.source_type_int
				children_start: start
				children_count: 1
			}))
		}
		mut tc := TypeChecker.new(&a)
		tc.top_level_idx = declarations
		tc.build_fn_name_indexes(&a)
		assert tc.fn_key_is_static_associated('bridge.C.Counter.read')
		assert !tc.fn_key_is_static_associated('C.Counter.read')
		assert !tc.method_can_be_called_on_receiver(Type(Struct{ name_id: flat.source_type_id('C.Counter') }),
			'read', 'bridge.C.Counter.read')
		assert tc.method_can_be_called_on_receiver(Type(Struct{ name_id: flat.source_type_id('C.Counter') }), 'read',
			'C.Counter.read')
	}
}
