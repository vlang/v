module transform

import os
import time

fn generic_numeric_field_program(directory string, name string, source string, check bool) os.Result {
	path := os.join_path(directory, name + '.v')
	os.write_file(path, source) or { panic(err) }
	return compile_generic_numeric_fixture(path, os.join_path(directory, name), check)
}

fn compile_generic_numeric_fixture(path string, output string, check bool) os.Result {
	mut args := [@VEXE, '-b', 'c', '-message-limit', '1000']
	if check { args << '-check' }
	args << ['-o', output, path]
	return os.exec(args)
}

const generic_numeric_batch_root = os.join_path(os.vtmp_dir(),
	'generic_numeric_batch_${os.getpid()}_${time.now().unix_nano()}')

const generic_numeric_runtime_sources = {
	'scalar_values':    generic_numeric_scalar_values_source
	'imported_alias':   generic_numeric_imported_alias_source
	'evaluation_order': generic_numeric_evaluation_order_source
	'mutable_receiver': generic_numeric_mutable_receiver_source
	'translated':       generic_numeric_translated_source
	'generic_callees':  generic_numeric_generic_callees_source
	'runtime_callees':  generic_numeric_runtime_callees_source
	'references':       generic_numeric_references_source
}

const generic_numeric_checked_cases = ['imported_alias', 'translated', 'generic_callees',
	'runtime_callees']

fn testsuite_end() {
	os.rmdir_all(generic_numeric_batch_root) or {}
}

fn write_generic_numeric_runtime_project(root string) ! {
	os.mkdir_all(os.join_path(root, 'numeric_fields'))!
	os.mkdir_all(os.join_path(root, 'state'))!
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "generic_numeric_fixtures" }')!
	os.write_file(os.join_path(root, 'numeric_fields', 'types.v'), generic_numeric_imported_alias_types)!
	os.write_file(os.join_path(root, 'state', 'state.v'), generic_numeric_receiver_state)!
	mut imports := []string{cap: generic_numeric_runtime_sources.len}
	mut branches := []string{cap: generic_numeric_runtime_sources.len}
	mut check_imports := []string{cap: generic_numeric_checked_cases.len}
	mut checks := []string{cap: generic_numeric_checked_cases.len}
	for name, fixture in generic_numeric_runtime_sources {
		// Keep each fixture's declarations and translated attributes in its own module.
		module_name := 'numeric_case_${name}'
		assert fixture.contains('module main\n') && fixture.contains('\nfn main() {'), name
		dir := os.join_path(root, module_name)
		os.mkdir_all(dir)!
		os.write_file(os.join_path(dir, 'case.v'), fixture.replace_once('module main\n',
			'module ${module_name}\n').replace_once('\nfn main() {', '\npub fn exercise() ! {'))!
		import_line := 'import ${module_name}'
		call := '${module_name}.exercise()!'
		imports << import_line
		branches << '"${name}" { ${call} }'
		if name in generic_numeric_checked_cases {
			check_imports << import_line
			checks << call
		}
	}
	os.write_file(os.join_path(root, 'run.v'), 'module main\nimport os\n${imports.join('\n')}
fn main() {
	match os.args[1] {
		${branches.join('\n\t\t')}
		else { panic("unknown generic numeric fixture") }
	}
}
')!
	os.write_file(os.join_path(root, 'check.v'), 'module main\n${check_imports.join('\n')}\nfn main() {\n\t${checks.join('\n\t')}\n}\n')!
}

fn run_generic_numeric_runtime_case(name string) ! {
	root := generic_numeric_batch_root
	suffix := $if windows { '.exe' } $else { '' }
	program := os.join_path(root, 'program' + suffix)
	checked := os.join_path(root, 'checked')
	if !os.is_file(os.join_path(root, 'check.v')) {
		write_generic_numeric_runtime_project(root)!
	}
	if name in generic_numeric_checked_cases && !os.is_file(checked) {
		check := compile_generic_numeric_fixture(os.join_path(root, 'check.v'),
			os.join_path(root, 'checked_program' + suffix), true)
		assert check.exit_code == 0, check.output
		os.write_file(checked, '')!
	}
	if !os.is_file(program) {
		pending := os.join_path(root, 'pending' + suffix)
		build := compile_generic_numeric_fixture(os.join_path(root, 'run.v'), pending, false)
		assert build.exit_code == 0, build.output
		os.mv(pending, program)!
	}
	run := os.exec([program, name])
	assert run.exit_code == 0, '${name}: ${run.output}'
}

fn test_generic_numeric_field_assignments_reject_incompatible_concrete_values() {
	mut programs := map[string]GenericNumericRejection{}
	for index, entry in [
		['f64', 'true', 'bool'],
		['f64', "'12'", 'string'],
		['int', 'false', 'bool'],
		['int', '1.5', 'f64'],
	] {
		for capture in [false, true] {
			body := if capture {
				'read := fn [value] [T] () ${entry[0]} { return Number{width: value}.width }\nreturn read()'
			} else {
				'return Number{width: value}.width'
			}
			programs['invalid_${index}_${capture}'] = GenericNumericRejection{'module main\nstruct Number { width ${entry[0]} }\nfn number[T](value T) ${entry[0]} { ${body} }\nfn main() { _ = number(${entry[1]}) }\n', 'not `${entry[2]}`'}
		}
	}
	check_generic_numeric_rejections('generic_numeric_fields', programs)
}

struct GenericNumericRejection {
	source   string
	mismatch string
}

// check_generic_numeric_rejections builds every program as a module of one project, once
// with -check and once without, and expects the `width` error of each in its own file.
fn check_generic_numeric_rejections(name string, programs map[string]GenericNumericRejection) {
	directory := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.mkdir_all(directory) or { panic(err) }
	defer { os.rmdir_all(directory) or {} }
	mut imports := []string{cap: programs.len}
	mut calls := []string{cap: programs.len}
	for module_name, program in programs {
		assert program.source.starts_with('module main\n') && program.source.contains('\nfn main() {')
		os.mkdir_all(os.join_path(directory, module_name)) or { panic(err) }
		os.write_file(os.join_path(directory, module_name, module_name + '.v'), 'module ${module_name}\n' +
			program.source.all_after('module main\n').replace_once('\nfn main() {', '\npub fn exercise() {')) or {
			panic(err)
		}
		imports << 'import ${module_name}'
		calls << '${module_name}.exercise()'
	}
	source := '${imports.join('\n')}\nfn main() {\n\t${calls.join('\n\t')}\n}\n'
	for check in [false, true] {
		result := generic_numeric_field_program(directory, 'main_${check}', source, check)
		assert result.exit_code != 0, 'invalid numeric fields compiled: ${result.output}'
		diagnostics := result.output.split_into_lines().filter(it.contains('cannot assign to field `width`'))
		for module_name, program in programs {
			assert diagnostics.any(it.contains(module_name + '.v:') && it.contains(program.mismatch)), '${module_name}: ${result.output}'
		}
	}
}

const generic_numeric_scalar_values_source = 'module main
type Measure = f64
struct Number { width f64 }
struct Model { width int height f32 }
struct Pair { first f64 second f64 }
struct Trace { mut: values []int }
fn (mut trace Trace) read(value int) !int { trace.values << value return value }
fn pair[M](mut model M) Pair {
    return Pair{first: model.values.len, second: model.read(2) or { panic(err) }}
}
fn direct[T](value T) f64 { return Number{width: value}.width }
fn captured[T](value T) f64 {
	read := fn [value] [T] () f64 { return Number{width: value}.width }
	return read()
}
fn model_width[M](model &M) f64 {
	read := fn [model] [M] () f64 { return Number{width: model.width}.width }
	return read()
}
fn model_height[M](model &M) f64 { return Number{width: model.height}.width }
fn divided[T](value T) f64 { return Number{width: value / 2}.width }
fn fallible[T](value T) !T { return value }
fn fallible_number[T](value T) f64 {
    read := fn [value] [T] () f64 { return Number{width: fallible(value) or { panic(err) }}.width }
    return read()
}
fn main() {
	assert direct(i8(-12)) == -12
	assert direct(i16(-34)) == -34
	assert direct(i32(-56)) == -56
	assert direct(i64(-78)) == -78
	assert direct(u8(12)) == 12
	assert direct(u16(34)) == 34
	assert direct(u32(56)) == 56
	assert direct(u64(78)) == 78
	assert captured(12) == 12
	assert captured(f32(1.25)) == 1.25
	assert captured(f64(2.5)) == 2.5
	assert captured(Measure(3.75)) == 3.75
	assert captured(1) / captured(2) == 0.5
	assert divided(3) == 1
	assert divided(f64(3)) == 1.5
	assert fallible_number(12) == 12
	assert fallible_number(f64(12.5)) == 12.5
	model := Model{width: 12, height: 1.25}
	assert model_width(&model) == 12
	assert model_height(&model) == 1.25
	mut trace := Trace{}
	observed := pair(mut trace)
	assert observed.first == 0
	assert observed.second == 2
	assert trace.values == [2]
}'

fn test_generic_numeric_fields_keep_valid_integer_float_and_alias_values() {
	run_generic_numeric_runtime_case('scalar_values') or { panic(err) }
}

fn test_numeric_field_errors_remain_separate_across_generic_instances() ! {
	directory := os.join_path(os.vtmp_dir(), 'numeric_field_diagnostics_${os.getpid()}')
	os.mkdir_all(directory)!
	defer { os.rmdir_all(directory) or {} }
	source := 'module main
struct Named { name string }
struct Number { width int }
fn number[T](value T) Number { return Number{width: value.name} }
fn main() {
    _ = number[int](1)
    _ = number[Named](Named{name: "named"})
}'
	for check in [false, true] {
		result := generic_numeric_field_program(directory, 'instances_${check}', source, check)
		assert result.exit_code != 0, result.output
		// Native Windows builds leave concrete member checks to the C compiler;
		// -check validates them everywhere, and other hosts also check during builds.
		$if windows {
			if check {
				assert result.output.contains('`int` has no property `name`'), result.output
			}
		} $else {
			assert result.output.contains('`int` has no property `name`'), result.output
		}
		assert result.output.count('cannot assign to field `width`') == 1, result.output
		assert result.output.contains('expected `int`, not `string`'), result.output
	}
}

const generic_numeric_imported_alias_types = 'module numeric_fields
pub type Measure = f64
pub struct Number {
pub:
	width Measure
}
'

const generic_numeric_imported_alias_source = 'module main
import numeric_fields
fn number[T](value T) numeric_fields.Number { return numeric_fields.Number{width: value} }
fn main() { assert f64(number(numeric_fields.Measure(12.5)).width) == 12.5 }
'

fn test_imported_numeric_alias_fields_validate_generic_values() ! {
	directory := os.join_path(os.vtmp_dir(), 'imported_numeric_fields_${os.getpid()}')
	os.mkdir_all(os.join_path(directory, 'numeric_fields'))!
	defer { os.rmdir_all(directory) or {} }
	os.write_file(os.join_path(directory, 'numeric_fields', 'types.v'), generic_numeric_imported_alias_types)!
	for index, value in ['true', '"12"'] {
		source := generic_numeric_imported_alias_source.all_before('fn main()') +
			'fn main() { _ = number(${value}) }\n'
		for check in [false, true] {
			result := generic_numeric_field_program(directory, 'imported_${index}_${check}', source, check)
			assert result.exit_code != 0, result.output
			assert result.output.contains('cannot assign to field `width`'), result.output
		}
	}
	run_generic_numeric_runtime_case('imported_alias')!
}

fn test_generic_numeric_fields_validate_fallible_generic_method_results() {
	directory := os.join_path(os.vtmp_dir(), 'generic_numeric_methods_${os.getpid()}')
	os.mkdir_all(directory) or { panic(err) }
	defer { os.rmdir_all(directory) or {} }
	for index, entry in [['bool', 'true'], ['string', "'12'"], ['int', '12'], ['f64', '12.5']] {
		verification := if entry[0] in ['bool', 'string'] {
			'_ = number(&value)'
		} else {
			'read_value := number(&value) assert read_value == ${entry[1]}'
		}
		source := 'module main\nstruct Number { width f64 }\nstruct Value { item ${entry[0]} }\nfn (value Value) get() !${entry[0]} { return value.item }\nfn number[M](model &M) f64 {\nread := fn [model] [M] () f64 { return Number{width: model.get() or { panic(err) }}.width }\nreturn read()\n}\nfn main() { value := Value{item: ${entry[1]}} ${verification} }\n'
		name := 'method_${index}'
		result := generic_numeric_field_program(directory, name, source, false)
		if entry[0] in ['bool', 'string'] {
			assert result.exit_code != 0, 'invalid generic method result compiled: ${source}'
			assert result.output.contains(name + '.v:'), result.output
			assert result.output.contains('cannot assign to field `width`'), result.output
			assert result.output.contains('not `${entry[0]}`'), result.output
		} else {
			assert result.exit_code == 0, result.output
			run := os.exec([os.join_path(directory, name)])
			assert run.exit_code == 0, run.output
		}
	}
}

const generic_numeric_evaluation_order_source = 'module main
struct Pair { first f64 second f64 }
struct Trace { mut: values []int }
fn (mut trace Trace) read(value int) !int {
    trace.values << value
    if value < 0 { return error("negative") }
    return value
}
fn pair[M](mut model M) Pair {
    return Pair{first: model.values.len, second: model.read(2) or { panic(err) }}
}
fn combine(first f64, second f64) Pair { return Pair{first: first, second: second} }
fn call_pair[M](mut model M) Pair {
    return combine(model.values.len, model.read(2) or { panic(err) })
}
fn main() {
    mut generic := Trace{}
    generic_pair := pair(mut generic)
    assert generic_pair.first == 0
    assert generic_pair.second == 2
    assert generic.values == [2]
    mut plain := Trace{}
    plain_pair := Pair{first: plain.values.len, second: plain.read(-2) or { 3 }}
    assert plain_pair.first == 0
    assert plain_pair.second == 3
    assert plain.values == [-2]
    mut called := Trace{}
    call_result := call_pair(mut called)
    assert call_result.first == 0
    assert call_result.second == 2
    assert called.values == [2]
}'

fn test_struct_initializers_and_call_arguments_evaluate_before_later_or_preludes() {
	run_generic_numeric_runtime_case('evaluation_order') or { panic(err) }
}

const generic_numeric_receiver_state = 'module state
@[heap]
pub struct Counter[T] { pub mut: updates int value T }
pub type Action = fn () !
pub fn (mut counter Counter[T]) update(value T) ! { counter.updates++ counter.value = value }
pub fn (mut counter Counter[T]) bind(source fn () !T) Action {
    return fn [mut counter, source] [T] () ! { counter.update(source()!)! }
}'

const generic_numeric_mutable_receiver_source = 'module main
import state
fn source() !int { return 2 }
fn main() {
    mut counter := &state.Counter[int]{}
    action := counter.bind(source)
    action()!
    action()!
    assert counter.updates == 2
    assert counter.value == 2
}'

fn test_imported_generic_mutable_receivers_keep_identity_before_or_arguments() {
	run_generic_numeric_runtime_case('mutable_receiver') or { panic(err) }
}

const generic_numeric_translated_source = '@[translated]
module main
struct Number { width f64 }
struct Integer { value int }
fn direct[T](value T) f64 { return Number{width: value}.width }
fn captured[T](value T) f64 {
    read := fn [value] [T] () f64 { return Number{width: value}.width }
    return read()
}
fn integer[T](value T) int { return Integer{value: value}.value }
fn main() {
    assert direct(true) == 1.0
    assert direct(false) == 0.0
    assert captured(true) == 1.0
    assert captured(false) == 0.0
    assert integer(true) == 1
    assert integer(false) == 0
}'

fn test_translated_generic_numeric_fields_keep_source_conversion_rules() {
	directory := os.join_path(os.vtmp_dir(), 'translated_generic_numeric_${os.getpid()}')
	os.mkdir_all(directory) or { panic(err) }
	defer { os.rmdir_all(directory) or {} }
	run_generic_numeric_runtime_case('translated') or { panic(err) }

	invalid := generic_numeric_translated_source.all_before('fn main()') + "fn main() { _ = direct('12') }\n"
	for check in [false, true] {
		result := generic_numeric_field_program(directory, 'translated_string', invalid, check)
		assert result.exit_code != 0, result.output
		assert result.output.contains('not `string`'), result.output
	}
}

const generic_numeric_generic_callees_source = 'module main
import json2
struct User { name string }
fn values() ![]int { return [2, 3] }
fn data() !string { return \'[{"name":"Ada"}]\' }
fn identity[T](value T) T { return value }
fn main() {
    assert identity[[]int](values() or { panic(err) }) == [2, 3]
    users := json2.decode[[]User](data() or { panic(err) }) or { panic(err) }
    assert users.len == 1
    assert users[0].name == \'Ada\'
}'

fn test_explicit_generic_callees_keep_type_arguments_before_fallible_arguments() {
	run_generic_numeric_runtime_case('generic_callees') or { panic(err) }
}

const generic_numeric_runtime_callees_source = 'module main
struct Trace { mut: steps []int callbacks []fn (int) int }
fn initial(value int) int { return value + 1 }
fn replacement(value int) int { return value + 20 }
fn callee_index(mut trace Trace) int { trace.steps << 1 return 0 }
fn argument(mut trace Trace) !int {
    trace.steps << 2
    trace.callbacks[0] = replacement
    return 5
}
fn main() {
    mut trace := Trace{callbacks: [initial]}
    result := trace.callbacks[callee_index(mut trace)](argument(mut trace) or { panic(err) })
    assert result == 6
    assert trace.steps == [1, 2]
    assert trace.callbacks[0](5) == 25
    mut indexed := Trace{callbacks: [initial]}
    index := 0
    indexed_result := indexed.callbacks[index](argument(mut indexed) or { panic(err) })
    assert indexed_result == 6
    assert indexed.steps == [2]
    assert indexed.callbacks[0](5) == 25
}'

fn test_function_array_callees_keep_runtime_order_before_fallible_arguments() {
	run_generic_numeric_runtime_case('runtime_callees') or { panic(err) }
}

const generic_numeric_references_source = 'module main
type Count = int
type Measure = f64
struct Number { width int }
struct Fraction { width f64 }
fn number[T](value &T) Number { return Number{width: value} }
fn fraction[T](value &T) Fraction { return Fraction{width: value} }
fn main() {
    value := 42
    alias_value := Count(7)
    fraction_value := Measure(1.25)
    assert number(value).width == 42
    assert number(alias_value).width == 7
    assert fraction(fraction_value).width == 1.25
}'

fn test_generic_numeric_fields_auto_dereference_matching_reference_values() {
	run_generic_numeric_runtime_case('references') or { panic(err) }
}

fn test_generic_numeric_fields_reject_references_to_incompatible_values() {
	mut programs := map[string]GenericNumericRejection{}
	for index, entry in [
		['int', "'wrong'", 'string'],
		['int', 'true', 'bool'],
		['int', '1.5', 'f64'],
		['f64', '1', 'int'],
	] {
		programs['bad_ref_${index}'] = GenericNumericRejection{'module main\nstruct Number { width ${entry[0]} }\nfn number[T](value &T) Number { return Number{width: value} }\nfn main() { value := ${entry[1]} _ = number(value) }\n', 'expected `${entry[0]}`, not `&${entry[2]}`'}
	}
	check_generic_numeric_rejections('generic_numeric_bad_references', programs)
}
