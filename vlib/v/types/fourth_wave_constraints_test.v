module types

import os
import v.flat

const fourth_constraint_limits = 'module limits\npub type Number = int | i64\n'

fn fourth_constraint_program(name string, source string, flags string) os.Result {
	return fourth_constraint_program_with_module(name, source, flags, fourth_constraint_limits)
}

fn fourth_constraint_program_with_module(name string, source string, flags string, dependency string) os.Result {
	return fourth_constraint_files(name, {
		os.join_path('limits', 'limits.v'): dependency
		'main.v':                           source
	}, flags)
}

fn fourth_constraint_files(name string, files map[string]string, flags string) os.Result {
	root := os.join_path(os.vtmp_dir(), 'fourth_constraint_${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'fourth_constraints' }\n") or { panic(err) }
	for relative_path, source in files {
		path := os.join_path(root, relative_path)
		os.mkdir_all(os.dir(path)) or { panic(err) }
		os.write_file(path, source) or { panic(err) }
	}
	return os.exec([@VEXE, '-check', '-nocolor', ...(os.split_args(flags) or { panic(err) }), root])
}

fn fourth_constraint_cases(name string, cases map[string]string, flags string) os.Result {
	mut files := {
		os.join_path('limits', 'limits.v'): fourth_constraint_limits
	}
	mut imports := []string{cap: cases.len}
	mut calls := []string{cap: cases.len}
	for case, source in cases {
		module_name := 'case_${case}'
		files[os.join_path(module_name, '${module_name}.v')] = 'module ${module_name}\n${source}\n'
		imports << 'import ${module_name}'
		calls << '${module_name}.check()'
	}
	files['main.v'] = '${imports.join('\n')}\nfn main() { ${calls.join('; ')} }\n'
	return fourth_constraint_files(name, files, flags)
}

fn test_fourth_constraints_count_imported_constraint_types_as_used() {
	mut cases := map[string]string{}
	for name, prefix in {
		'qualified':   'import limits\nfn accept[T limits.Number](value T) T { return value }'
		'aliased':     'import limits as bound\nfn accept[T bound.Number](value T) T { return value }'
		'selective':   'import limits { Number }\nfn accept[T Number](value T) T { return value }'
		'local_alias': 'import limits\ntype Number = limits.Number\nfn accept[T Number](value T) T { return value }'
	} {
		cases[name] = '${prefix}\npub fn check() { println(accept(1)) }'
	}
	for flags in ['-W', '-W -no-parallel'] {
		result := fourth_constraint_cases('imported_bounds', cases, flags)
		assert result.exit_code == 0, result.output
	}
	invalid := fourth_constraint_program('invalid_bound', 'module main
import limits
fn accept[T limits.Number](value T) T { return value }
fn main() { println(accept("bad")) }
', '-W')
	assert invalid.exit_code != 0, invalid.output
	assert invalid.output.contains('it is not in its constraint `limits.Number`'), invalid.output
	assert !invalid.output.contains('imported but never used'), invalid.output
	unused := fourth_constraint_program('unused', 'module main
import limits
fn accept[T int](value T) T { return value }
fn main() { println(accept(1)) }
', '-W')
	assert unused.exit_code != 0, unused.output
	assert unused.output.contains('imported but never used'), unused.output
}

fn test_fourth_constraints_reject_growing_sum_declarations() {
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
	result := fourth_constraint_cases('growing_sums', cases, '')
	assert result.exit_code != 0, result.output
	assert !result.output.contains('it is not in its constraint'), result.output
	diagnostics := result.output.split_into_lines().filter(it.contains(': error: ')
		&& it.contains('Expanding[int]` cannot expand a recursive sum type'))
	for name in cases.keys() {
		assert diagnostics.any(it.contains('case_${name}.v:')), '${name}: ${result.output}'
	}
}

fn test_fourth_constraints_keep_finite_aliases_and_reject_value_cycles() {
	finite := fourth_constraint_program('finite', 'module main
type Part[T] = T | bool
type First = Part[int]
type Values = Part[First] | Part[Part[string]]
fn accept[T Values](value T) T { return value }
fn main() { println(accept(1)); println(accept("ok")); println(accept(true)) }
', '')
	assert finite.exit_code == 0, finite.output
	regular := fourth_constraint_program('regular', 'module main
type Part[T] = T | bool
type Recursive[T] = T | Part[Recursive[T]]
fn accept[T Recursive[int]](value T) T { return value }
fn main() { println(accept(1)); println(accept(true)) }
', '')
	assert regular.exit_code != 0, regular.output
	assert regular.output.contains('cannot be defined recursively'), regular.output
}

fn test_fourth_constraints_accept_deep_struct_embedding_families() {
	mut source := 'module main\nstruct Base { n int }\n'
	mut previous := 'Base'
	for i in 1 .. 51 {
		name := 'Wrap${i}'
		source += 'struct ${name} { ${previous} }\n'
		previous = name
	}
	source += 'fn accept[T Base](value T) int { return value.n }\nfn main() { println(accept(Wrap50{})) }\n'
	result := fourth_constraint_program('deep', source, '')
	assert result.exit_code == 0, result.output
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

fn test_fourth_constraints_reject_changing_recursive_value_layouts() {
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
	result := fourth_constraint_cases('recursive_layouts', cases, '')
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines().filter(it.contains(': error: ')
		&& it.contains('cannot be defined recursively'))
	for name in cases.keys() {
		assert diagnostics.any(it.contains('case_${name}.v:')), '${name}: ${result.output}'
	}
}

fn test_fourth_constraints_ignore_growth_in_atomic_or_unused_arguments() {
	mut cases := map[string]string{}
	for name, declaration in {
		'array':           'type Values[T] = int | []Values[[]T]'
		'unused_argument': 'type Dormant[U] = bool | string\ntype Values[T] = T | Dormant[Values[[]T]]'
	} {
		cases[name] = '${declaration}\nfn accept[T Values[int]](value T) T { return value }\npub fn check() { println(accept(1)) }'
	}
	result := fourth_constraint_cases('allowed_growth', cases, '')
	assert result.exit_code == 0, result.output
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

fn test_fourth_constraints_reject_composed_parameter_growth() {
	result := fourth_constraint_program('composed_growth', 'module main
type Part[T] = T | bool
type Expanding[T, U] = T | Part[Expanding[[]U, int]] | Part[Expanding[int, []T]]
fn accept[T Expanding[int, int]](value T) T { return value }
fn main() { println(accept(1)) }
', '')
	assert result.exit_code != 0, result.output
	assert result.output.contains('cannot expand a recursive sum type'), result.output
}

fn test_fourth_constraints_preserve_distinct_alias_members() {
	positive := fourth_constraint_cases('alias_members', {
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
	}, '')
	assert positive.exit_code == 0, positive.output
	negative := fourth_constraint_program('alias_member_invalid', 'module main
type Integer = int
type Part[T] = T | bool
fn accept[T Part[Integer]](value T) T { return value }
fn main() { println(accept(1)) }
', '')
	assert negative.exit_code != 0, negative.output
	assert negative.output.contains('it is not in its constraint `Part[Integer]`'), negative.output
}

fn test_fourth_constraints_reject_value_cycles_in_imported_modules() {
	definitions := {
		'permutation': 'pub type Recursive[T, U] = T | Part[Recursive[U, T]]\npub fn accept[T Recursive[int, string]](value T) T { return value }'
		'constant':    'pub type Recursive[T] = T | Part[Recursive[int]]\npub fn accept[T Recursive[string]](value T) T { return value }'
		'growth':      'pub type Expanding[T] = T | Part[Expanding[[]T]]
pub fn accept[T Expanding[int]](value T) T { return value }
'
	}
	mut files := map[string]string{}
	mut calls := []string{cap: definitions.len}
	for name, definition in definitions {
		files[os.join_path(name, 'limits', 'limits_${name}.v')] = 'module limits\npub type Part[T] = T | bool\n${definition}\n'
		second_call := if name == 'growth' { '' } else { '; println(limits.accept("ok"))' }
		files['case_${name}.v'] = 'import ${name}.limits\nfn check_${name}() { println(limits.accept(1))${second_call} }\n'
		calls << 'check_${name}()'
	}
	files['main.v'] = 'fn main() { ${calls.join('; ')} }\n'
	result := fourth_constraint_files('imported_cycles', files, '')
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines().filter(it.contains(': error: '))
	for name in definitions.keys() {
		message := if name == 'growth' {
			'Expanding[int]` cannot expand a recursive sum type'
		} else {
			'cannot be defined recursively'
		}
		assert diagnostics.any((it.contains('limits_${name}.v:') || it.contains('case_${name}.v:'))
			&& it.contains(message)), '${name}: ${result.output}'
	}
}

fn test_recursive_sum_diagnostic_locates_imported_generic_field() {
	result := fourth_constraint_program_with_module('recursive_field', 'module main
import limits
type Node = limits.Box[Node] | int
fn main() {}
', '', 'module limits
pub struct Box[T] {
pub:
	value T
}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('limits.v:4:2: error:'), result.output
	assert result.output.contains('field `limits.Box[Node].value` closes the cycle'), result.output
	assert result.output.contains('use `&Node` or `[]Node`'), result.output
}
