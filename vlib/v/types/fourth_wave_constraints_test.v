module types

import os
import time
import v.flat

const fourth_constraint_limits = 'module limits\npub type Number = int | i64\n'

fn fourth_constraint_files(name string, files map[string]string, flags []string) os.Result {
	root := os.join_path(os.vtmp_dir(), 'fourth_constraint_${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'fourth_constraints' }\n") or { panic(err) }
	for relative_path, source in files {
		path := os.join_path(root, relative_path)
		os.mkdir_all(os.dir(path)) or { panic(err) }
		os.write_file(path, source) or { panic(err) }
	}
	mut compiler := [@VEXE]
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' {
			compiler << '-glibc'
		}
	}
	return os.exec([...compiler, '-check', '-nocolor', ...flags, root])
}

fn add_fourth_constraint_cases(mut files map[string]string, cases map[string]string, entry_calls []string) {
	mut imports := []string{cap: cases.len}
	mut calls := entry_calls.clone()
	for name, source in cases {
		module_name := 'case_${name}'
		files[os.join_path(module_name, '${module_name}.v')] = 'module ${module_name}\n${source}\n'
		imports << 'import ${module_name}'
		calls << '${module_name}.check()'
	}
	files['main.v'] = '${imports.join('\n')}\nfn main() { ${calls.join('; ')} }\n'
}

enum FourthConstraintBatch {
	accepted
	rejected
	import_rejections
}

const fourth_constraint_batch_root = os.join_path(os.vtmp_dir(),
	'fourth_constraint_batch_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fourth_constraint_batch_root) or {}
}

fn fourth_constraint_batch_output(batch FourthConstraintBatch) !string {
	log := os.join_path(fourth_constraint_batch_root, '${batch}.log')
	if !os.is_file(log) {
		mut files := map[string]string{}
		mut cases := map[string]string{}
		mut calls := []string{}
		mut flags := []string{}
		match batch {
			.accepted {
				cases = fourth_constraint_allowed_cases()
				for name, source in fourth_constraint_alias_cases() {
					cases[name] = source
				}
				cases['finite'] = fourth_constraint_finite
				cases['deep'] = fourth_constraint_deep()
			}
			.rejected {
				cases = fourth_constraint_growing_cases()
				for name, source in fourth_constraint_layout_cases() {
					cases[name] = source
				}
				cases['regular'] = fourth_constraint_regular
				cases['composed_growth'] = fourth_constraint_composed
				cases['alias_member_invalid'] = fourth_constraint_invalid_alias_member
				calls = add_fourth_constraint_imported_cycles(mut files)
				files['recursive_field.v'] = fourth_constraint_recursive_field
				files[os.join_path('limits', 'limits.v')] = fourth_constraint_box_limits
				flags << ['-message-limit', '1000']
			}
			.import_rejections {
				cases['invalid_bound'] = fourth_constraint_invalid_bound
				cases['unused'] = fourth_constraint_unused_import
				files[os.join_path('limits', 'limits.v')] = fourth_constraint_limits
				flags << '-W'
			}
		}
		add_fourth_constraint_cases(mut files, cases, calls)
		result := fourth_constraint_files('batch_${batch}', files, flags)
		if batch == .accepted {
			assert result.exit_code == 0, result.output
		} else {
			assert result.exit_code != 0, result.output
		}
		os.mkdir_all(fourth_constraint_batch_root)!
		os.write_file(log, result.output)!
	}
	return os.read_file(log)
}

fn fourth_constraint_diagnostics(output string, file string) []string {
	return output.split_into_lines().filter(it.contains(': error: ') && it.contains(file + ':'))
}

const fourth_constraint_finite = 'type Part[T] = T | bool
type First = Part[int]
type Values = Part[First] | Part[Part[string]]
fn accept[T Values](value T) T { return value }
pub fn check() { println(accept(1)); println(accept("ok")); println(accept(true)) }
'

const fourth_constraint_regular = 'type Part[T] = T | bool
type Recursive[T] = T | Part[Recursive[T]]
fn accept[T Recursive[int]](value T) T { return value }
pub fn check() { println(accept(1)); println(accept(true)) }
'

const fourth_constraint_composed = 'type Part[T] = T | bool
type Expanding[T, U] = T | Part[Expanding[[]U, int]] | Part[Expanding[int, []T]]
fn accept[T Expanding[int, int]](value T) T { return value }
pub fn check() { println(accept(1)) }
'

const fourth_constraint_invalid_alias_member = 'type Integer = int
type Part[T] = T | bool
fn accept[T Part[Integer]](value T) T { return value }
pub fn check() { println(accept(1)) }
'

const fourth_constraint_invalid_bound = 'import limits
fn accept[T limits.Number](value T) T { return value }
pub fn check() { println(accept("bad")) }
'

const fourth_constraint_unused_import = 'import limits
fn accept[T int](value T) T { return value }
pub fn check() { println(accept(1)) }
'

fn fourth_constraint_deep() string {
	mut source := 'module main\nstruct Base { n int }\n'
	mut previous := 'Base'
	for i in 1 .. 51 {
		name := 'Wrap${i}'
		source += 'struct ${name} { ${previous} }\n'
		previous = name
	}
	source += 'fn accept[T Base](value T) int { return value.n }\nfn main() { println(accept(Wrap50{})) }\n'
	return source.all_after('module main\n').replace_once('fn main()', 'pub fn check()')
}

fn fourth_constraint_growing_cases() map[string]string {
	mut cases := map[string]string{}
	for name, declaration in {
		'array_growth':          'type Part[T] = T | bool\ntype Expanding[T] = T | Part[Expanding[[]T]]'
		'mutual_growth':         'type Part[T] = T | bool\ntype Expanding[T] = T | Part[Other[[]T]]\ntype Other[T] = T | Part[Expanding[[]T]]'
		'alias_growth':          'type Part[T] = T | bool\ntype Growing[T] = []T\ntype Expanding[T] = T | Part[Expanding[Growing[T]]]'
		'identity_alias_growth': 'type Part[T] = T | bool\ntype Identity[T] = T\ntype Expanding[T] = T | Part[Expanding[Identity[T]]]'
		'constant_alias_growth': 'type Part[T] = T | bool\ntype Drop[T] = int\ntype Expanding[T] = T | Part[Expanding[Drop[T]]]'
	} {
		cases[name] = '${declaration}
fn accept[T Expanding[int]](value T) T { return value }
pub fn check() { println(accept([]int{})) }
'
	}
	return cases
}

fn fourth_constraint_layout_cases() map[string]string {
	mut cases := map[string]string{}
	for name, definition in {
		'constant':                   'type Recursive[T] = T | Part[Recursive[int]]\nfn accept[T Recursive[string]](value T) T { return value }\npub fn check() { println(accept("ok")); println(accept(1)); println(accept(true)) }'
		'constant_array':             'type Recursive[T] = T | Part[Recursive[[]int]]\nfn accept[T Recursive[int]](value T) T { return value }\npub fn check() { println(accept(1)); println(accept([]int{})); println(accept(true)) }'
		'permutation':                'type Recursive[T, U] = T | Part[Recursive[U, T]]\nfn accept[T Recursive[int, string]](value T) T { return value }\npub fn check() { println(accept(1)); println(accept("ok")); println(accept(true)) }'
		'acyclic_replacement':        'type Recursive[T, U] = T | Part[Recursive[[]U, int]]\nfn accept[T Recursive[int, string]](value T) T { return value }\npub fn check() { println(accept(1)); println(accept([]string{})); println(accept([]int{})) }'
		'constant_alias_replacement': 'type Identity[T] = T\ntype Recursive[T] = T | Part[Recursive[Identity[int]]]\nfn accept[T Recursive[string]](value T) T { return value }\npub fn check() { println(accept("ok")); println(accept(Identity[int](1))); println(accept(true)) }'
	} {
		cases[name] = 'type Part[T] = T | bool\n${definition}'
	}
	return cases
}

fn fourth_constraint_allowed_cases() map[string]string {
	mut cases := map[string]string{}
	for name, declaration in {
		'array':           'type Values[T] = int | []Values[[]T]'
		'unused_argument': 'type Dormant[U] = bool | string\ntype Values[T] = T | Dormant[Values[[]T]]'
	} {
		cases[name] = '${declaration}\nfn accept[T Values[int]](value T) T { return value }\npub fn check() { println(accept(1)) }'
	}
	return cases
}

fn fourth_constraint_alias_cases() map[string]string {
	return {
		'alias_member':           'type Integer = int
type Part[T] = T | bool
fn accept[T Part[Integer]](value T) T { return value }
pub fn check() { println(accept(Integer(1))); println(accept(true)) }
'
		'alias_and_plain_member': 'type Integer = int
type Part[T] = T | bool
type Values = Part[Integer] | Part[int]
fn accept[T Values](value T) T { return value }
pub fn check() { println(accept(Integer(1))); println(accept(1)); println(accept(true)) }
'
	}
}

fn add_fourth_constraint_imported_cycles(mut files map[string]string) []string {
	definitions := {
		'permutation': 'pub type Recursive[T, U] = T | Part[Recursive[U, T]]\npub fn accept[T Recursive[int, string]](value T) T { return value }'
		'constant':    'pub type Recursive[T] = T | Part[Recursive[int]]\npub fn accept[T Recursive[string]](value T) T { return value }'
		'growth':      'pub type Expanding[T] = T | Part[Expanding[[]T]]
pub fn accept[T Expanding[int]](value T) T { return value }
'
	}
	mut calls := []string{cap: definitions.len}
	for name, definition in definitions {
		files[os.join_path(name, 'limits', 'limits_${name}.v')] = 'module limits\npub type Part[T] = T | bool\n${definition}\n'
		second_call := if name == 'growth' { '' } else { '; println(limits.accept("ok"))' }
		files['imported_cycle_${name}.v'] = 'import ${name}.limits\nfn check_${name}() { println(limits.accept(1))${second_call} }\n'
		calls << 'check_${name}()'
	}
	return calls
}

const fourth_constraint_recursive_field = 'module main
import limits
type Node = limits.Box[Node] | int
'

const fourth_constraint_box_limits = 'module limits
pub struct Box[T] {
pub:
	value T
}
'

fn test_fourth_constraints_count_imported_constraint_types_as_used() ! {
	mut cases := map[string]string{}
	for name, prefix in {
		'qualified':   'import limits\nfn accept[T limits.Number](value T) T { return value }'
		'aliased':     'import limits as bound\nfn accept[T bound.Number](value T) T { return value }'
		'selective':   'import limits { Number }\nfn accept[T Number](value T) T { return value }'
		'local_alias': 'import limits\ntype Number = limits.Number\nfn accept[T Number](value T) T { return value }'
	} {
		cases[name] = '${prefix}\npub fn check() { println(accept(1)) }'
	}
	for flags in [['-W'], ['-W', '-no-parallel']] {
		mut files := {
			os.join_path('limits', 'limits.v'): fourth_constraint_limits
		}
		add_fourth_constraint_cases(mut files, cases, [])
		result := fourth_constraint_files('imported_bounds', files, flags)
		assert result.exit_code == 0, result.output
	}
	output := fourth_constraint_batch_output(.import_rejections)!
	invalid := fourth_constraint_diagnostics(output, 'case_invalid_bound.v')
	assert invalid.any(it.contains('it is not in its constraint `limits.Number`')), output
	assert !invalid.any(it.contains('imported but never used')), output
	unused := fourth_constraint_diagnostics(output, 'case_unused.v')
	assert unused.any(it.contains('imported but never used')), output
}

fn test_fourth_constraints_reject_growing_sum_declarations() ! {
	output := fourth_constraint_batch_output(.rejected)!
	for name in fourth_constraint_growing_cases().keys() {
		diagnostics := fourth_constraint_diagnostics(output, 'case_${name}.v')
		assert diagnostics.any(it.contains('Expanding[int]` cannot expand a recursive sum type')), '${name}: ${output}'
		assert !diagnostics.any(it.contains('it is not in its constraint')), '${name}: ${output}'
	}
}

fn test_fourth_constraints_keep_finite_aliases_and_reject_value_cycles() ! {
	fourth_constraint_batch_output(.accepted)!
	output := fourth_constraint_batch_output(.rejected)!
	assert fourth_constraint_diagnostics(output, 'case_regular.v').any(it.contains('cannot be defined recursively')), output
}

fn test_fourth_constraints_accept_deep_struct_embedding_families() ! {
	fourth_constraint_batch_output(.accepted)!
}

fn test_fourth_constraints_struct_embedding_cycles_terminate() {
	tc := TypeChecker{
		a:                      &flat.FlatAst{}
		struct_embed_receivers: flat.SourceTypeListBindings.from_names({
			'CycleA': ['CycleB', 'Exit']
			'CycleB': ['CycleA']
			'Exit':   ['Base']
		})
	}
	assert tc.struct_embeds(flat.source_type_id('CycleA'), flat.source_type_id('Base'))
	assert !tc.struct_embeds(flat.source_type_id('CycleA'), flat.source_type_id('Missing'))
}

fn test_fourth_constraints_reject_changing_recursive_value_layouts() ! {
	output := fourth_constraint_batch_output(.rejected)!
	for name in fourth_constraint_layout_cases().keys() {
		diagnostics := fourth_constraint_diagnostics(output, 'case_${name}.v')
		assert diagnostics.any(it.contains('cannot be defined recursively')), '${name}: ${output}'
	}
}

fn test_fourth_constraints_ignore_growth_in_atomic_or_unused_arguments() ! {
	fourth_constraint_batch_output(.accepted)!
}

fn test_fourth_constraints_parameter_dependencies_require_a_growing_cycle() {
	assert sum_constraint_arguments_expand(['[]T'], ['T'])
	assert sum_constraint_arguments_expand(['U', '[]T'], ['T', 'U'])
	assert sum_constraint_arguments_expand(['bool', '[][]U'], ['T', 'U'])
	assert !sum_constraint_arguments_expand(['[]int'], ['T'])
	assert !sum_constraint_arguments_expand(['U', 'T'], ['T', 'U'])
	assert !sum_constraint_arguments_expand(['[]U', 'int'], ['T', 'U'])
	assert !sum_constraint_arguments_expand(['[]U', '[]V', 'bool'], ['T', 'U', 'V'])
}

fn test_fourth_constraints_reject_composed_parameter_growth() ! {
	output := fourth_constraint_batch_output(.rejected)!
	assert fourth_constraint_diagnostics(output, 'case_composed_growth.v').any(it.contains('cannot expand a recursive sum type')), output
}

fn test_fourth_constraints_preserve_distinct_alias_members() ! {
	fourth_constraint_batch_output(.accepted)!
	output := fourth_constraint_batch_output(.rejected)!
	assert fourth_constraint_diagnostics(output, 'case_alias_member_invalid.v').any(it.contains('it is not in its constraint `Part[Integer]`')), output
}

fn test_fourth_constraints_reject_value_cycles_in_imported_modules() ! {
	output := fourth_constraint_batch_output(.rejected)!
	for name in ['permutation', 'constant', 'growth'] {
		diagnostics := [
			...fourth_constraint_diagnostics(output, 'limits_${name}.v'),
			...fourth_constraint_diagnostics(output, 'imported_cycle_${name}.v'),
		]
		message := if name == 'growth' {
			'Expanding[int]` cannot expand a recursive sum type'
		} else {
			'cannot be defined recursively'
		}
		assert diagnostics.any(it.contains(message)), '${name}: ${output}'
	}
}

fn test_recursive_sum_diagnostic_locates_imported_generic_field() ! {
	output := fourth_constraint_batch_output(.rejected)!
	assert output.contains('limits.v:4:2: error:'), output
	assert output.contains('field `limits.Box[Node].value` closes the cycle'), output
	assert output.contains('use `&Node` or `[]Node`'), output
}
