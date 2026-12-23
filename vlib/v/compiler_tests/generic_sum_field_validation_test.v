module main

import os

const generic_sum_missing_field = 'struct FieldNumber {
	value int
}
struct FieldNegation {
	inner int
}
type FieldExpr = FieldNegation | FieldNumber

fn read_field[T](e T) int {
	return e.value
}

fn main() {
	println(read_field(FieldExpr(FieldNumber{3})))
}
'

const generic_sum_mismatched_field = 'struct FieldNumber {
	value int
}
struct FieldText {
	value string
}
type FieldExpr = FieldNumber | FieldText

fn read_field[T](e T) {
	println(e.value)
}

fn main() {
	read_field(FieldExpr(FieldNumber{3}))
}
'

const generic_sum_method_field = 'struct FieldNumber {
	value int
}
struct FieldNegation {
	inner int
}
type FieldExpr = FieldNegation | FieldNumber

struct FieldBox[T] {
	item T
}

fn (box FieldBox[T]) read() int {
	return box.item.value
}

fn main() {
	println(FieldBox[FieldExpr]{item: FieldNumber{3}}.read())
}
'

const generic_sum_valid_fields = 'struct FieldFirst {
	value int
}
struct FieldSecond {
	value int
}
type FieldExpr = FieldFirst | FieldSecond

fn read_field[T](e T) int {
	return e.value
}

struct FieldBox[T] {
	item T
}

fn (box FieldBox[T]) read() int {
	return box.item.value
}

struct FieldOther {
	inner int
}
type NarrowExpr = FieldFirst | FieldOther

fn read_narrowed[T](e T) int {
	if e is FieldFirst {
		return e.value
	}
	return 0
}

fn main() {
	assert read_field(FieldExpr(FieldFirst{3})) == 3
	assert read_field(FieldExpr(FieldSecond{7})) == 7
	assert FieldBox[FieldExpr]{item: FieldSecond{9}}.read() == 9
	assert read_narrowed(NarrowExpr(FieldFirst{11})) == 11
	assert read_narrowed(NarrowExpr(FieldOther{13})) == 0
}
'

fn compile_generic_sum_field_modes(name string, source string, build_flags []string) []os.Result {
	dir := os.join_path(os.vtmp_dir(), 'generic_sum_fields_${name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'main.v')
	os.write_file(path, source) or { panic(err) }
	mut jobs := []thread os.Result{}
	for i, flags in [['-check'], ['-check', '-no-parallel'], build_flags] {
		output := os.join_path(dir, 'program_${i}')
		jobs << spawn os.exec([@VEXE, '-nocolor', '-o', output, ...flags, path])
	}
	return jobs.wait()
}

fn test_generic_sum_fields_require_a_common_field() {
	for name, source in {
		'missing':    generic_sum_missing_field
		'mismatched': generic_sum_mismatched_field
		'method':     generic_sum_method_field
	} {
		for result in compile_generic_sum_field_modes(name, source, []string{}) {
			assert result.exit_code != 0, result.output
			assert result.output.contains('field `value` does not exist or have the same type in these sumtype `FieldExpr` variants:'), result.output
			assert !result.output.contains('C compilation error'), result.output
		}
	}
}

fn test_generic_sum_common_fields_and_smartcasts_still_work() {
	for result in compile_generic_sum_field_modes('valid', generic_sum_valid_fields, ['run']) {
		assert result.exit_code == 0, result.output
	}
}
