module types

import os
import v.flat
import v.parser
import v.pref

fn test_function_alias_source_lookup_keeps_declaration_scope() {
	root := os.join_path(os.vtmp_dir(), 'function_alias_scope_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	sources := {
		'alpha.v': 'module alpha
pub type JobFn = fn () !
pub type Chained = JobFn
pub type Generic[T] = fn (T) T
pub struct Job {
pub:
	f JobFn @[required]
}
'
		'beta.v':  'module beta
pub type JobFn = fn (mut int) string
pub struct Job {
pub:
	f JobFn @[required]
}
'
		'main.v':  'module main
import alpha as jobs
type JobFn = fn (bool) bool
struct MainJob {
	f JobFn @[required]
}
'
	}
	mut p := parser.Parser.new(pref.new_preferences())
	for name, source in sources {
		path := os.join_path(root, name)
		os.write_file(path, source)!
		p.parse_file(path)
	}
	a := p.a
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	for indexed in [false, true] {
		if indexed {
			tc.check_decl_indexes = tc.new_check_decl_indexes()
		}
		for module_name in ['alpha', 'beta', 'main'] {
			tc.cur_module = module_name
			tc.cur_file = os.join_path(root, '${module_name}.v')
			for alias_name, expected in {
				'alpha.JobFn':        'fn () !'
				'alpha.Chained':      'fn () !'
				'alpha.Generic[int]': 'fn (int) int'
				'beta.JobFn':         'fn (mut int) string'
				'JobFn':              if module_name == 'alpha' {
					'fn () !'
				} else if module_name == 'beta' {
					'fn (mut int) string'
				} else {
					'fn (bool) bool'
				}
			} {
				actual := tc.source_fn_alias_type_text_id(flat.source_type_id(alias_name)) or {
					panic('missing function alias ${alias_name}')
				}
				assert flat.source_type_name(actual) == expected, '${module_name}: ${alias_name}'
			}
			for struct_name, expected in {
				'alpha.Job': 'fn () !'
				'beta.Job':  'fn (mut int) string'
				'MainJob':   'fn (bool) bool'
			} {
				actual, _ := tc.struct_field_diagnostic_fn_type(flat.source_type_id(struct_name),
					'f', 0) or { panic('missing field ${struct_name}.f') }
				assert flat.source_type_name(actual) == expected, '${module_name}: ${struct_name}.f'
			}
			if module_name == 'main' {
				actual := tc.source_fn_alias_type_text_id(flat.source_type_id('jobs.JobFn')) or {
					panic('missing imported alias')
				}
				assert flat.source_type_name(actual) == 'fn () !'
			}
		}
	}
}

fn test_cross_module_callback_preserves_nested_selective_import() {
	root := os.join_path(os.vtmp_dir(), 'fn_alias_import_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'geo', 'shape'))!
	defer { os.rmdir_all(root) or {} }
	os.mkdir_all(os.join_path(root, 'draw'))!
	os.mkdir_all(os.join_path(root, 'other'))!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'callback' }\n")!
	os.write_file(os.join_path(root, 'geo', 'shape', 'shape.v'), 'module shape
pub struct Value {
pub:
	n int
}
')!
	os.write_file(os.join_path(root, 'other', 'other.v'), 'module other
pub struct Value {}
pub fn hello() {}
')!
	os.write_file(os.join_path(root, 'draw', 'draw.v'), 'module draw
import geo.shape { Value }
pub type Callback = fn (x Value) Value

pub fn run(callback Callback) int {
	return callback(Value{1}).n
}
')!
	os.write_file(os.join_path(root, 'main.v'), 'import draw
import other
import geo.shape { Value }

fn twice(x Value) Value {
	return Value{x.n * 2}
}

fn main() {
	other.hello()
	assert draw.run(twice) == 2
}
')!
	result := os.exec([@VEXE, '-nocache', 'run', root])
	assert result.exit_code == 0, result.output
}

fn test_function_alias_static_method_default() {
	for method in ['', 'fn FnPtr.nop(_ voidptr) {}'] {
		mut p := parser.Parser.new(pref.new_preferences())
		a := p.parse_text('fn_alias.v', 'module main
type FnPtr = fn (voidptr)
${method}
struct Holder {
    callback FnPtr = FnPtr.nop
}
fn main() {
    _ = Holder{}
}
')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := TypeChecker.new(a)
		tc.collect(a)
		tc.check_semantics()
		if method.len == 0 {
			assert tc.errors.len == 1, tc.errors.str()
			assert tc.errors[0].msg == 'unknown method: `FnPtr.nop`', tc.errors.str()
		} else {
			assert tc.errors.len == 0, tc.errors.str()
		}
	}
}
