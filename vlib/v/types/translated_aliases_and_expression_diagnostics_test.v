module main

import os
import time

const translated_scope_fixtures = {
	'cast_arguments':  '@[translated]
module main
type uintptr_t = uint
fn check_cast_arguments() {
	_ = uintptr_t("invalid")
	_ = uint("invalid")
	_ = missing_typedef(42)
}
'
	'regular_casts':   'module main
enum Token { zero one }
fn check_regular_casts() {
	value := 1
	_ = Token(value)
	_ = bool(value)
}
'
	'pointer_binding': '@[translated]
module main
struct debug_info { value int }
fn use_shadow(debug_info fn (int) int) {
	_ = &debug_info(0)
}
fn check_pointer_binding() {
	use_shadow(fn (value int) int { return value })
}
'
	'memory_scope':    'module main
fn check_memory_scope() {
	state := &State{}
	state.count++
	mut values := [3, 5]!
	pointer := unsafe { &values[1] }
	println(unsafe { pointer[-1] })
	println(pointer[0])
	println(unsafe { values[-1] })
}
'
	'global_shadow':   '@[has_globals]
module main
struct AliasState { mut: count int }
__global count = int(5)
fn state_alias(state &AliasState) &AliasState { return state }
fn echo_count(count int) int { return count }
fn check_global_shadow() {
	state := AliasState{count: 40}
	state_alias(&state).count |= 2
	translated()
}
'
	'array_args':      'module main
fn check_array_args() {
	values := [1, 2]!
	pointer_arg(values)
	pointer := unsafe { &values[0] }
	_ = pointer == values
}
'
	'reference_scope': 'module main
fn check_reference_scope() { _ = Cell{}; _ = translated_cell() }
'
	'required_fields': '@[translated]
module main
struct Required { value int @[required] }
fn check_required_fields() {
	_ = Required{}
	_ = Cell{link: "invalid"}
}
'
	'enum_scope':      'module main
fn check_enum_scope() { _ = Code{}; translated() }
'
	'enum_position':   '@[translated]
module main
fn check_enum_position() { _ = Code{1} }
'
	'borrow_scope':    'module main
struct BorrowState { value int }
fn escaped(state &BorrowState) { alias := state; _ = alias }
fn check_borrow_scope() {
	values := [3, 5]!
	pointer := &values[0]
	_ = pointer
}
'
	'borrow_store':    '@[translated]
module main
fn check_borrow_store() {
	values := [3, 5]!
	pointer := &values[0] + 1
	_ = pointer
}
'
	'shift_alias':     '@[translated]
module main
type ShiftAlias = int
fn check_shift_alias() { value := ShiftAlias(1); _ = value << 40 }
'
}

const translated_scope_root = os.join_path(os.vtmp_dir(),
	'translated_scope_diagnostics_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(translated_scope_root) or {}
}

fn translated_scope_diagnostics(name string) ![]string {
	root := translated_scope_root
	main_file := os.join_path(root, 'main.v')
	if !os.is_file(main_file) {
		os.mkdir_all(root)!
		for case, source in translated_scope_fixtures {
			os.write_file(os.join_path(root, '${case}.v'), source)!
		}
		os.write_file(os.join_path(root, 'translated_support.v'), '@[translated]
module main
struct State { count int }
struct Cell { link &int }
enum Code { zero one }
fn translated_cell() Cell { return Cell{} }
fn translated() {}
fn pointer_arg(values &int) {}
')!
		calls := translated_scope_fixtures.keys().map('check_${it}()')
		os.write_file(main_file, 'fn main() { ${calls.join('; ')} }\n')!
	}
	mut diagnostics := []string{cap: 2}
	for i, flags in [[]string{}, ['-no-parallel', '-nocache']] {
		path := os.join_path(root, 'diagnostics_${i}.txt')
		if !os.is_file(path) {
			result := os.exec([@VEXE, ...flags, '-message-limit', '10000', '-check', root])
			assert result.exit_code != 0, result.output
			assert !result.output.contains('translated_support.v:'), result.output
			os.write_file(path, result.output)!
		}
		lines := os.read_lines(path)!
		diagnostics << lines.filter(it.contains('${name}.v:') && it.contains(': error: ')).join('\n')
	}
	return diagnostics
}

fn test_translated_alias_casts_preserve_argument_checks() {
	for diagnostics in translated_scope_diagnostics('cast_arguments')! {
		assert diagnostics.contains('cannot cast'), diagnostics
		assert diagnostics.contains('to `uintptr_t`'), diagnostics
		assert diagnostics.contains('to `uint`'), diagnostics
		assert diagnostics.contains('unknown function: missing_typedef'), diagnostics
		assert !diagnostics.contains('unknown function: uintptr_t'), diagnostics
	}
}

fn test_translated_cast_rules_do_not_leak_into_regular_files() {
	for diagnostics in translated_scope_diagnostics('regular_casts')! {
		assert diagnostics.contains('casting numbers to enums'), diagnostics
		assert diagnostics.contains('cannot cast to bool'), diagnostics
	}
}

fn test_translated_pointer_cast_does_not_override_function_bindings() {
	for diagnostics in translated_scope_diagnostics('pointer_binding')! {
		assert diagnostics.contains('cannot take the address of debug_info(0)'), diagnostics
	}
}

fn test_translated_memory_rules_are_local_to_the_source_file() {
	for diagnostics in translated_scope_diagnostics('memory_scope')! {
		assert diagnostics.contains('field `count`'), diagnostics
		assert diagnostics.contains('is immutable'), diagnostics
		assert diagnostics.contains('pointer indexing is only allowed in `unsafe` blocks'), diagnostics
		assert diagnostics.contains('negative index `-1`'), diagnostics
	}
}

fn test_ordinary_files_keep_global_shadow_and_alias_checks() {
	for diagnostics in translated_scope_diagnostics('global_shadow')! {
		assert diagnostics.contains('shadows a global variable'), diagnostics
		assert diagnostics.contains('aliases mutable data from an immutable value'), diagnostics
	}
}

fn test_translated_array_decay_does_not_leak_into_regular_calls() {
	for diagnostics in translated_scope_diagnostics('array_args')! {
		assert diagnostics.contains('cannot use `[2]int` as `&int`'), diagnostics
		assert diagnostics.contains('infix expr:'), diagnostics
	}
}

fn test_translated_reference_defaults_do_not_leak_into_ordinary_initializers() {
	for diagnostics in translated_scope_diagnostics('reference_scope')! {
		assert diagnostics.contains('reference field `Cell.link` must be initialized'), diagnostics
	}
}

fn test_translated_reference_defaults_preserve_required_and_typed_fields() {
	for diagnostics in translated_scope_diagnostics('required_fields')! {
		assert diagnostics.contains('field `Required.value` must be initialized'), diagnostics
		assert diagnostics.contains('reference field must be initialized with reference'), diagnostics
	}
}

fn test_empty_enum_initializers_remain_limited_to_translated_files() {
	for name in ['enum_scope', 'enum_position'] {
		for diagnostics in translated_scope_diagnostics(name)! {
			assert diagnostics.contains('cannot initialize enums'), diagnostics
		}
	}
}

fn test_pointer_borrows_keep_local_storage_checks() {
	for diagnostics in translated_scope_diagnostics('borrow_scope')! {
		assert diagnostics.contains('cannot reference fixed array'), diagnostics
		assert diagnostics.contains('cannot be assigned outside'), diagnostics
	}
}

fn test_translated_fixed_array_borrow_cannot_be_stored() {
	for diagnostics in translated_scope_diagnostics('borrow_store')! {
		assert diagnostics.contains('cannot reference fixed array'), diagnostics
	}
}

fn test_translated_int_alias_shift_count_uses_c_width() {
	for diagnostics in translated_scope_diagnostics('shift_alias')! {
		assert diagnostics.contains('shift count for type `ShiftAlias` too large'), diagnostics
	}
}

fn test_ordinary_alias_parameters_keep_their_value_type() {
	root := os.join_path(os.vtmp_dir(), 'translated_pointer_params_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'translated.v'), '@[translated]\nmodule main\nfn translated() {}\n')!
	os.write_file(os.join_path(root, 'main.v'), 'module main
type IntPtr = &int
fn read(mut pointer IntPtr) int { return **pointer }
fn main() {
	value := 42
	mut pointer := &value
	_ = read(mut pointer)
	translated()
}
')!
	mut compiler := [@VEXE]
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' {
			compiler << '-glibc'
		}
	}
	for flags in ['', '-no-parallel -nocache'] {
		result := os.exec([...compiler, ...(os.split_args(flags) or { panic(err) }), '-check',
			root])
		assert result.exit_code != 0, result.output
		assert result.output.contains('invalid indirect of `int`'), result.output
	}
}

fn test_repeated_optional_cast_condition_is_rejected() {
	root := os.join_path(os.vtmp_dir(), 'match_cast_pattern_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), 'module main
enum Choice { first second }
fn choose(value ?Choice) int {
	return match true {
		value == ?Choice(.first) { 1 }
		value == ?Choice(.first) { 2 }
		else { 0 }
	}
}
fn main() { println(choose(.first)) }
')!
	for flags in ['', '-no-parallel -nocache'] {
		result := os.exec([@VEXE, ...(os.split_args(flags) or { panic(err) }), '-check', root])
		assert result.exit_code != 0, result.output
		assert result.output.contains('is handled more than once'), result.output
	}
}

fn c_scalar_cast_compiler_args() []string {
	mut args := [@VEXE]
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			args << ['-gc', 'none']
			$if glibc ? {
				args << ['-d', 'glibc']
			}
		}
	}
	return args
}

fn test_opaque_c_scalar_typedef_casts_to_numbers_and_runes() {
	root := os.join_path(os.vtmp_dir(), 'opaque_c_scalar_casts_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, '#include <wchar.h>
@[typedef]
struct C.wchar_t {}
type Character = C.wchar_t
fn main() {
	r := rune(65)
	value := unsafe { *(&Character(&r)) }
	assert rune(value) == r
	assert u64(value) == 65
	assert f64(value) == 65.0
	raw := unsafe { *(&C.wchar_t(&r)) }
	assert rune(raw) == r
}
')!
	compiler := c_scalar_cast_compiler_args()
	for flags in [[]string{}, ['-no-parallel', '-nocache']] {
		result := os.exec([...compiler, ...flags, 'run', source])
		assert result.exit_code == 0, result.output
	}
}

fn test_c_struct_typedef_with_fields_cannot_cast_to_numbers_or_runes() {
	root := os.join_path(os.vtmp_dir(), 'c_struct_numeric_casts_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, '@[typedef]
struct C.Record {
	value int
}
fn main() {
	value := C.Record{value: 65}
	_ = rune(value)
	_ = int(value)
}
')!
	mut compiler := c_scalar_cast_compiler_args()
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' {
			compiler << '-glibc'
		}
	}
	for flags in [[]string{}, ['-no-parallel', '-nocache']] {
		result := os.exec([...compiler, ...flags, '-check', source])
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot cast struct `C.Record` to `rune`'), result.output
		assert result.output.contains('cannot cast type `C.Record` to `int`'), result.output
	}
}

fn postfix_diagnostic_compiler_args() []string {
	mut args := [@VEXE]
	$if linux && glibc ? {
		job := os.getenv('GITHUB_JOB')
		if job == 'sanitize-memory-clang' {
			args << ['-d', 'glibc']
		} else if job == 'sanitize-address-clang-without-gc' {
			args << '-glibc'
		}
	}
	return args
}

fn test_postfix_value_diagnostics_skip_complete_nested_comments() {
	root := os.join_path(os.vtmp_dir(), 'postfix_nested_trivia_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	trivia := ['/* outer /* nested */ end */', '/* outer /* one */ /* two */ end */',
		'/* outer /* nested */ ) ] */']
	mut program := 'module main\nfn take(value int) int { return value }\nfn main() {\n mut x := 0\n values := [1, 2]\n'
	for gap in trivia {
		program += ' _ = take(x++${gap})\n _ = values[x--${gap}]\n'
	}
	program += '}\n'
	os.write_file(source, program)!
	compiler := postfix_diagnostic_compiler_args()
	for flags in [[]string{}, ['-no-parallel', '-nocache']] {
		for mode in [[]string{}, ['-prod'], ['-W']] {
			result := os.exec([...compiler, ...flags, ...mode, '-check', source])
			assert (result.exit_code != 0) == ('-W' in mode), result.output
			for op in ['++', '--'] {
				message := '`${op}` operator can only be used as a statement'
				assert result.output.count(message) == trivia.len, result.output
			}
		}
	}
}

fn test_delimiters_inside_nested_comments_do_not_warn_on_postfix_values() {
	root := os.join_path(os.vtmp_dir(), 'postfix_nested_false_warning_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main
fn main() {
 mut x := 0
 first := x++ /* outer /* inner */ ) */ + 1
 second := x-- /* outer /* inner */ ] */ + 1
 _ = first
 _ = second
}
')!
	compiler := postfix_diagnostic_compiler_args()
	for flags in [[]string{}, ['-no-parallel', '-nocache']] {
		result := os.exec([...compiler, ...flags, '-W', '-check', source])
		assert result.exit_code == 0, result.output
		assert !result.output.contains('operator can only be used as a statement'), result.output
	}
}

fn test_unused_for_loop_variables_in_check_modes() {
	fixture := os.join_path(@VEXEROOT, 'vlib/v/checker/tests/unused_for_loop_variable.vv')
	root := os.join_path(os.vtmp_dir(), 'unused_for_loop_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, os.read_file(fixture)!)!
	unused := ['j', 'k', 'array_value', 'array_index', 'unused_value', 'map_key', 'map_value',
		'iterator_value', 'reused']
	for flags in [[]string{}, ['-no-parallel', '-nocache']] {
		for warnings_as_errors in [false, true] {
			mut args := [@VEXE, ...flags, '-check']
			if warnings_as_errors {
				args << '-W'
			}
			args << source
			result := os.exec(args)
			assert result.exit_code == if warnings_as_errors { 1 } else { 0 }, result.output
			assert result.output.count('unused variable:') == unused.len, result.output
			for name in unused {
				assert result.output.count('unused variable: `${name}`') == 1, result.output
			}
		}
	}
}
