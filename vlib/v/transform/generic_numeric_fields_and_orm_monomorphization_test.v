import os
import strings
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

fn generic_numeric_module_source(module_name string, fixture string) string {
	assert fixture.contains('module main\n') && fixture.contains('\nfn main() {'), module_name
	return fixture.replace_once('module main\n', 'module ${module_name}\n').replace_once('\nfn main() {',
		'\npub fn exercise() ! {')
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
		dir := os.join_path(root, module_name)
		os.mkdir_all(dir)!
		os.write_file(os.join_path(dir, 'case.v'), generic_numeric_module_source(module_name,
			fixture))!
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
	for name in os.args[1..] {
		match name {
			${branches.join('\n\t\t\t')}
			else { panic("unknown generic numeric fixture") }
		}
	}
}
')!
	os.write_file(os.join_path(root, 'check.v'), 'module main\n${check_imports.join('\n')}\nfn main() {\n\t${checks.join('\n\t')}\n}\n')!
}

fn run_generic_numeric_runtime_cases(names ...string) ! {
	root := generic_numeric_batch_root
	suffix := $if windows { '.exe' } $else { '' }
	program := os.join_path(root, 'program' + suffix)
	checked := os.join_path(root, 'checked')
	if !os.is_file(os.join_path(root, 'check.v')) {
		write_generic_numeric_runtime_project(root)!
	}
	if !os.is_file(checked) && names.any(it in generic_numeric_checked_cases) {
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
	run := os.exec([program, ...names])
	assert run.exit_code == 0, '${names}: ${run.output}'
}

struct GenericNumericRejection {
	name       string
	source     string
	mismatch   string
	build_only bool
}

fn generic_numeric_value_rejections() []GenericNumericRejection {
	mut programs := []GenericNumericRejection{}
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
			programs << GenericNumericRejection{
				name:     'invalid_${index}_${capture}'
				source:   'module main\nstruct Number { width ${entry[0]} }\nfn number[T](value T) ${entry[0]} { ${body} }\nfn main() { _ = number(${entry[1]}) }\n'
				mismatch: 'not `${entry[2]}`'
			}
		}
	}
	return programs
}

fn test_generic_numeric_field_assignments_reject_incompatible_concrete_values() ! {
	check_generic_numeric_rejections(generic_numeric_value_rejections())!
}

fn generic_numeric_rejection_output(check bool) !string {
	root := os.join_path(generic_numeric_batch_root, 'rejections')
	log := os.join_path(root, 'rejected_${check}.log')
	if !os.is_file(log) {
		programs := [
			...generic_numeric_value_rejections(),
			...generic_numeric_reference_rejections(),
			...generic_numeric_imported_alias_rejections(),
			...generic_numeric_method_rejections(),
			generic_numeric_translated_rejection(),
		]
		os.mkdir_all(os.join_path(root, 'numeric_fields'))!
		os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "generic_numeric_rejections" }')!
		os.write_file(os.join_path(root, 'numeric_fields', 'types.v'), generic_numeric_imported_alias_types)!
		mut imports := []string{cap: programs.len}
		mut calls := []string{cap: programs.len}
		for program in programs {
			if check && program.build_only {
				continue
			}
			dir := os.join_path(root, program.name)
			os.mkdir_all(dir)!
			os.write_file(os.join_path(dir, program.name + '.v'),
				generic_numeric_module_source(program.name, program.source))!
			imports << 'import ${program.name}'
			calls << '${program.name}.exercise()!'
		}
		source := '${imports.join('\n')}\nfn main() {\n\t${calls.join('\n\t')}\n}\n'
		result := generic_numeric_field_program(root, 'reject_${check}', source, check)
		assert result.exit_code != 0, 'invalid numeric fields compiled: ${result.output}'
		os.write_file(log, result.output)!
	}
	return os.read_file(log)
}

// Each named test checks its own fixture diagnostics in the shared output.
fn check_generic_numeric_rejections(programs []GenericNumericRejection) ! {
	for check in [false, true] {
		if check && programs.all(it.build_only) {
			continue
		}
		output := generic_numeric_rejection_output(check)!
		diagnostics := output.split_into_lines().filter(it.contains('cannot assign to field `width`'))
		for program in programs {
			if !check || !program.build_only {
				assert diagnostics.any(it.contains(program.name + '.v:') && it.contains(program.mismatch)), '${program.name}: ${output}'
			}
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

fn test_generic_numeric_fields_convert_valid_values_and_references() ! {
	run_generic_numeric_runtime_cases('scalar_values', 'imported_alias', 'translated', 'references')!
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

fn generic_numeric_imported_alias_rejections() []GenericNumericRejection {
	mut programs := []GenericNumericRejection{}
	for index, value in ['true', '"12"'] {
		programs << GenericNumericRejection{
			name:   'imported_${index}'
			source: generic_numeric_imported_alias_source.all_before('fn main()') +
				'fn main() { _ = number(${value}) }\n'
		}
	}
	return programs
}

fn test_imported_numeric_alias_fields_reject_incompatible_values() ! {
	check_generic_numeric_rejections(generic_numeric_imported_alias_rejections())!
}

fn generic_numeric_method_source(value_type string, value string, verification string) string {
	return 'module main\nstruct Number { width f64 }\nstruct Value { item ${value_type} }\nfn (value Value) get() !${value_type} { return value.item }\nfn number[M](model &M) f64 {\nread := fn [model] [M] () f64 { return Number{width: model.get() or { panic(err) }}.width }\nreturn read()\n}\nfn main() { value := Value{item: ${value}} ${verification} }\n'
}

fn generic_numeric_method_rejections() []GenericNumericRejection {
	return [
		GenericNumericRejection{
			name:       'method_0'
			source:     generic_numeric_method_source('bool', 'true', '_ = number(&value)')
			mismatch:   'not `bool`'
			build_only: true
		},
		GenericNumericRejection{
			name:       'method_1'
			source:     generic_numeric_method_source('string', "'12'", '_ = number(&value)')
			mismatch:   'not `string`'
			build_only: true
		},
	]
}

fn test_generic_numeric_fields_validate_fallible_generic_method_results() ! {
	check_generic_numeric_rejections(generic_numeric_method_rejections())!
	directory := os.join_path(os.vtmp_dir(), 'generic_numeric_methods_${os.getpid()}')
	os.mkdir_all(directory)!
	defer { os.rmdir_all(directory) or {} }
	for entry in [['int', '12'], ['f64', '12.5']] {
		source := generic_numeric_method_source(entry[0], entry[1],
			'read_value := number(&value) assert read_value == ${entry[1]}')
		name := 'method_${entry[0]}'
		result := generic_numeric_field_program(directory, name, source, false)
		assert result.exit_code == 0, result.output
		run := os.exec([os.join_path(directory, name)])
		assert run.exit_code == 0, run.output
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

fn test_generic_initializers_and_calls_keep_evaluation_order_with_or_blocks() ! {
	run_generic_numeric_runtime_cases('evaluation_order', 'generic_callees', 'runtime_callees')!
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

fn test_imported_generic_mutable_receivers_keep_identity_before_or_arguments() ! {
	run_generic_numeric_runtime_cases('mutable_receiver')!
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

fn generic_numeric_translated_rejection() GenericNumericRejection {
	return GenericNumericRejection{
		name:     'translated_string'
		source:   generic_numeric_translated_source.all_before('fn main()') +
			"fn main() { _ = direct('12') }\n"
		mismatch: 'not `string`'
	}
}

fn test_translated_generic_numeric_fields_reject_incompatible_values() ! {
	check_generic_numeric_rejections([generic_numeric_translated_rejection()])!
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

fn generic_numeric_reference_rejections() []GenericNumericRejection {
	mut programs := []GenericNumericRejection{}
	for index, entry in [
		['int', "'wrong'", 'string'],
		['int', 'true', 'bool'],
		['int', '1.5', 'f64'],
		['f64', '1', 'int'],
	] {
		programs << GenericNumericRejection{
			name:     'bad_ref_${index}'
			source:   'module main\nstruct Number { width ${entry[0]} }\nfn number[T](value &T) Number { return Number{width: value} }\nfn main() { value := ${entry[1]} _ = number(value) }\n'
			mismatch: 'expected `${entry[0]}`, not `&${entry[2]}`'
		}
	}
	return programs
}

fn test_generic_numeric_fields_reject_references_to_incompatible_values() ! {
	check_generic_numeric_rejections(generic_numeric_reference_rejections())!
}

fn test_orm_monomorphization_with_many_fields_finishes() {
	root := os.join_path(os.vtmp_dir(), 'orm_monomorphize_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut source := strings.new_builder(20_000)
	source.write_string('module main\nimport db.sqlite\nstruct Big {\n')
	for i in 0 .. 1000 {
		source.writeln('\tf${i} int')
	}
	source.write_string("}\nfn main() {\nmut db := sqlite.connect(':memory:') or { panic(err) }\n_ := sql db { select from Big where f0 == 1 }!\n}\n")
	input := os.join_path(root, 'main.v')
	output := os.join_path(root, 'main.c')
	os.write_file(input, source.str())!
	mut child := os.new_process(@VEXE)
	child.set_args(['-no-retry-compilation', '-nocache', '-o', output, input])
	mut environment := os.environ()
	environment.delete('VFLAGS')
	environment.delete('VOSARGS')
	environment['VJOBS'] = '1'
	child.set_environment(environment)
	child.set_redirect_stdio_merged()
	child.run()
	defer { child.close() }
	deadline := time.now().add(120 * time.second)
	for child.is_alive() && time.now() < deadline {
		time.sleep(20 * time.millisecond)
	}
	if child.is_alive() {
		child.signal_kill()
		child.wait()
		assert false, 'ORM monomorphization did not finish within 120 seconds'
		return
	}
	child.wait()
	assert child.code == 0, child.stdout_slurp()
	assert os.exists(output)
}
