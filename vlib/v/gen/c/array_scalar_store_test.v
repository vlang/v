module main

import os
import time
import v.cmdexec

const scalar_array_root = os.join_path(os.vtmp_dir(),
	'scalar_array_codegen_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(scalar_array_root) or {}
}

fn scalar_array_program(unchecked bool) !string {
	name := if unchecked { 'unchecked' } else { 'checked' }
	output := os.join_path(scalar_array_root, '${name}.c')
	if !os.is_file(output) {
		os.mkdir_all(scalar_array_root)!
		input := os.join_path(scalar_array_root, 'main.v')
		repeated := '\ta << i64(1)\n\ta[0] = i64(2)\n'.repeat(32)
		os.write_file(input, '
type Scalar = i64

fn checked_store(mut a []i64, i int, value i64) {
	a[i] = value
}

fn append_scalar(mut a []i64, value i64) {
	a << value
}

fn append_alias(mut a []Scalar, value Scalar) {
	a << value
}

fn checked_string(mut a []string, i int, value string) {
	a[i] = value
}

fn append_string(mut a []string, value string) {
	a << value
}

fn checked_compound(mut a []i64, i int, value i64) {
	a[i] += value
}

fn checked_compound_sub(mut a []i64, i int, value i64) {
	a[i] -= value
}

fn checked_compound_mul(mut a []i64, i int, value i64) {
	a[i] *= value
}

fn checked_compound_div(mut a []i64, i int, value i64) {
	a[i] /= value
}

fn checked_compound_shift(mut a []i64, i int, value i64) {
	a[i] <<= value
}

fn checked_compound_pow(mut a []i64, i int, value i64) {
	a[i] **= value
}

fn checked_compound_float(n int, alpha f64, x []f64, mut y []f64) {
	for i in 0 .. n {
		y[i] += alpha * x[i]
	}
}

@[markused]
fn repeated_scalars(mut a []i64) {
${repeated}
}

fn main() {
	mut a := []i64{len: 2}
	checked_store(mut a, 0, 42)
	append_scalar(mut a, 43)
	append_alias(mut []Scalar{}, Scalar(44))
	checked_string(mut []string{len: 1}, 0, "a")
	append_string(mut []string{}, "a")
	checked_compound(mut a, 0, 1)
	checked_compound_sub(mut a, 0, 3)
	checked_compound_mul(mut a, 0, 2)
	checked_compound_div(mut a, 0, 4)
	checked_compound_shift(mut a, 0, 1)
	checked_compound_pow(mut a, 0, 2)
	assert a[0] == 1600, a[0].str()
	mut y := [f64(1), 2]
	checked_compound_float(2, 2.0, [f64(1), 1], mut y)
	assert y == [f64(3), 4], y.str()
}
')!
		flags := if unchecked { ['-d', 'no_bounds_checking'] } else { []string{} }
		scalar_array_generate(input, output, flags)
	}
	return os.read_file(output)!
}

fn scalar_array_library() !string {
	root := os.join_path(scalar_array_root, 'library')
	output := os.join_path(root, 'library.c')
	if os.is_file(output) {
		return os.read_file(output)!
	}
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "scalar_array_probes" }')!
	modules := {
		'scalar_callback': '
module scalar_callback

fn array_push(mut values []i64, value &i64) {
	values[0] = *value + 1000
}

@[markused]
pub fn check_callback() {
	mut values := []i64{len: 1, cap: 4, init: 1}
	value := i64(42)
	array_push(mut values, &value)
}
'
		'scalar_library':  '
module scalar_library

@[markused]
pub fn append(mut values []i64, value i64) {
	values << value
}
'
		'scalar_generic':  '
module scalar_generic

fn array_push[T](mut values []T, value &T) {
	values[0] = *value
}

@[markused]
pub fn check_generic_callback() {
	mut values := []i64{len: 1, cap: 4, init: 1}
	value := i64(42)
	array_push(mut values, &value)
}
'
	}
	mut imports := []string{cap: modules.len}
	for name, source in modules {
		dir := os.join_path(root, name)
		os.mkdir_all(dir)!
		os.write_file(os.join_path(dir, 'probe.v'), source)!
		imports << 'import ${name}'
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main\n${imports.join('\n')}\n')!
	scalar_array_generate(root, output, ['-shared'])
	return os.read_file(output)!
}

// Keep the global array_push in its own fixture so it cannot shadow the other probes.
fn scalar_array_global() !string {
	root := os.join_path(scalar_array_root, 'global')
	os.mkdir_all(root)!
	input := os.join_path(root, 'global.v')
	output := os.join_path(root, 'global.c')
	os.write_file(input, '
@[has_globals]
module scalar_global

__global array_push = fn (mut values []i64, value &i64) {
	values[0] = *value + 1000
}

@[markused]
pub fn check() {
	mut values := []i64{len: 1, cap: 4, init: 1}
	value := i64(42)
	array_push(mut values, &value)
}

@[markused]
pub fn append(mut values []i64, value i64) {
	values << value
}
')!
	scalar_array_generate(input, output, ['-shared'])
	return os.read_file(output)!
}

fn scalar_array_generate(input string, output string, flags []string) {
	// V1-hosted unit tests get a shared V3 compiler from their runner.
	shared_v3 := os.getenv('V3_TEST_UNIT_SHARED_V3')
	compiler := if shared_v3 != '' { shared_v3 } else { @VEXE }
	// MSVC cannot generate the Linux C requested by these probes.
	environment := if os.getenv('VFLAGS').contains('msvc') {
		{
			'VFLAGS': ''
		}
	} else {
		map[string]string{}
	}
	compiled := cmdexec.run_in_merged_with_env(compiler, ['-gc', 'none', '-os', 'linux', '-arch',
		'amd64', ...flags, '-o', output, input], '', environment)
	if compiled.exit_code != 0 {
		os.rm(output) or {}
	}
	assert compiled.exit_code == 0, compiled.output
}

fn test_checked_scalar_store_has_a_typed_success_path() {
	generated := scalar_array_program(false)!
	store := scalar_array_body(generated, 'checked_store')
	assert store.contains('__internal_symbol_scalar_store(i64,'), store
	helper := scalar_array_helper(generated, 'store')
	assert helper.contains('->data'), helper
	assert helper.contains('->len'), helper
	// A C int would turn 1 << 32 into index zero before checking the length.
	assert helper.contains('i64 __internal_symbol_scalar_store_index_'), helper
	assert helper.contains('else { array__set('), helper
	assert !store.contains('&(i64[]){'), store
	// Composite lowering keeps its established helper.
	assert scalar_array_body(generated, 'checked_string').contains('array__set(')
	// A compound assignment on a scalar element updates it in place instead of
	// copying the value through array__set().
	for name in ['checked_compound', 'checked_compound_sub', 'checked_compound_mul',
		'checked_compound_float'] {
		body := scalar_array_body(generated, name)
		assert body.contains('__internal_symbol_scalar_compound_store('), body
		assert !body.contains('array__set'), body
	}
	// Operators with their own lowering keep the bounds-checked store.
	for name in ['checked_compound_div', 'checked_compound_shift', 'checked_compound_pow'] {
		assert scalar_array_body(generated, name).contains('array__set('), name
	}
}

fn test_compound_scalar_store_has_a_typed_success_path() {
	generated := scalar_array_program(false)!
	helper := scalar_array_helper(generated, 'compound_store')
	assert helper.contains('->data'), helper
	assert helper.contains('->len'), helper
	// The index keeps its 64-bit width, like the plain store.
	assert helper.contains('i64 __internal_symbol_scalar_compound_store_index_'), helper
	// A bad index panics before the element is read and before the RHS runs.
	before_rhs := helper.all_before(' OP (V)')
	assert before_rhs.contains('->len ? ((T*)'), before_rhs
	assert before_rhs.contains(' : *(T*)array_get('), before_rhs
	// The RHS may resize the array, so the store checks the bounds again.
	after_rhs := helper.all_after(' OP (V)')
	assert after_rhs.contains('->len) { '), after_rhs
	assert after_rhs.contains('->data)['), after_rhs
	assert after_rhs.contains('else { array__set('), after_rhs
}

// The fast path must not change the values the program computes.
fn test_compound_scalar_store_keeps_its_result() {
	scalar_array_program(false)!
	input := os.join_path(scalar_array_root, 'main.v')
	executed := cmdexec.run(@VEXE, ['-gc', 'none', 'run', input])
	assert executed.exit_code == 0, executed.output
}

// The RHS of a compound store can change the element or resize the array. The
// old value is read first, and the store goes to the current buffer.
fn test_compound_scalar_store_with_a_rhs_that_changes_the_array() {
	os.mkdir_all(scalar_array_root)!
	input := os.join_path(scalar_array_root, 'rhs_effects.v')
	os.write_file(input, "
import os

fn change(mut a []int) int {
	a[0] = 100
	return 5
}

fn change_float(mut a []f64) f64 {
	a[0] = 100
	return 5
}

fn change_byte(mut a []u8) u8 {
	a[0] = 100
	return 10
}

fn grow(mut a []int) int {
	for i in 0 .. 1000 {
		a << i
	}
	a[0] = 100
	return 5
}

fn shrink(mut a []int) int {
	a.clear()
	println('rhs ran')
	return 5
}

fn main() {
	mut a := [1]
	match os.args[1] {
		'shrink' {
			a[0] += shrink(mut a)
			println('stored')
		}
		'bad_index' {
			a[os.args.len] += shrink(mut a)
			println('stored')
		}
		else {
			a[0] += change(mut a)
			assert a == [6]
			a = [1]
			a[0] -= change(mut a)
			assert a == [-4]
			a = [2]
			a[0] *= change(mut a)
			assert a == [10]
			mut f := [1.5]
			f[0] += change_float(mut f)
			assert f == [6.5]
			mut b := [u8(250)]
			b[0] += change_byte(mut b)
			assert b == [u8(4)]
			a = [1]
			a[0] += grow(mut a)
			assert a.len == 1001
			assert a[0] == 6
			assert a[1000] == 999
			println('values ok')
		}
	}
}
")!
	mut executables := []string{}
	mut builds := []thread os.Result{}
	for i, flags in [[]string{}, ['-cc', 'cc']] {
		// Keep the MSVC job on its own compiler.
		if flags.len > 0 && os.user_os() == 'windows' {
			continue
		}
		exe := os.join_path(scalar_array_root, 'rhs_effects_${i}.exe')
		executables << exe
		builds << spawn cmdexec.run(@VEXE, [...flags, '-gc', 'none', '-o', exe, input])
	}
	for i, compiled in builds.wait() {
		assert compiled.exit_code == 0, compiled.output
		exe := executables[i]
		values := cmdexec.run(exe, ['values'])
		assert values.exit_code == 0, values.output
		assert values.output.contains('values ok'), values.output
		// The array is empty when the store runs, so the store must panic.
		shrunk := cmdexec.run(exe, ['shrink'])
		assert shrunk.exit_code != 0, shrunk.output
		assert shrunk.output.contains('rhs ran'), shrunk.output
		assert shrunk.output.contains('index out of range'), shrunk.output
		assert !shrunk.output.contains('stored'), shrunk.output
		// A bad index panics before the RHS has any effect.
		bad := cmdexec.run(exe, ['bad_index'])
		assert bad.exit_code != 0, bad.output
		assert bad.output.contains('index out of range'), bad.output
		assert !bad.output.contains('rhs ran'), bad.output
	}
}

fn test_scalar_append_has_a_typed_spare_capacity_path() {
	generated := scalar_array_program(false)!
	macro := '#define _v_ap('
	assert generated.count(macro) == 1
	definition := generated.all_after(macro).all_before('\n')
	assert definition.contains('->data'), definition
	assert definition.contains('->len >= 0'), definition
	assert definition.contains('->len <'), definition
	assert definition.contains('->cap'), definition
	assert definition.contains('ArrayFlags__is_slice'), definition
	assert definition.contains('else { array_push('), definition
	for name in ['append_scalar', 'append_alias'] {
		body := scalar_array_body(generated, name)
		assert body.count('_v_ap(') == 1, body
		assert !body.contains('->data'), body
		assert !body.contains('[]){'), body
	}
	assert !scalar_array_body(generated, 'append_string').contains('_v_ap(')
}

fn test_scalar_store_respects_disabled_bounds_checking() {
	generated := scalar_array_program(true)!
	store := scalar_array_body(generated, 'checked_store')
	assert store.contains('__internal_symbol_scalar_store(i64,'), store
	helper := scalar_array_helper(generated, 'store')
	assert helper.contains('->data'), helper
	assert !helper.contains('->len'), helper
	assert !helper.contains('array__set('), helper
	compound := scalar_array_body(generated, 'checked_compound')
	assert compound.contains('__internal_symbol_scalar_compound_store(i64,'), compound
	compound_helper := scalar_array_helper(generated, 'compound_store')
	assert compound_helper.contains('->data'), compound_helper
	assert !compound_helper.contains('->len'), compound_helper
	assert !compound_helper.contains('array_get('), compound_helper
	assert !compound_helper.contains('array__set('), compound_helper
	// The old value is still read before the RHS runs.
	assert compound_helper.all_before(' OP (V)').contains('->data)['), compound_helper
}

fn test_scalar_fast_paths_are_shared_across_statements() {
	generated := scalar_array_program(false)!
	assert generated.count('#define _v_ap(') == 1
	assert generated.count('#define __internal_symbol_scalar_store(') == 1
	body := scalar_array_body(generated, 'repeated_scalars')
	assert body.count('_v_ap(') == 32, body
	assert body.count('__internal_symbol_scalar_store(') == 32, body
	// MSVC lowering finds statement boundaries before macro expansion. A
	// missing terminator can hoist the next expression out of its scope.
	mut statements := 0
	for line in body.split_into_lines() {
		if line.contains('__internal_symbol_scalar_store(') || line.contains('_v_ap(') {
			assert line.trim_space().ends_with(');'), line
			statements++
		}
	}
	assert statements == 64
	assert !body.contains('->cap'), body
	assert !body.contains('->data'), body
	// Keep the repeated operations compact instead of copying each fast-path block.
	assert body.len < 12_000, 'scalar append/store output grew to ${body.len} bytes'
}

fn test_unchecked_scalar_store_without_builtins_has_its_helper() {
	os.mkdir_all(scalar_array_root)!
	input := os.join_path(scalar_array_root, 'no_builtin.v')
	output := os.join_path(scalar_array_root, 'no_builtin.c')
	os.write_file(input, '@[markused]\npub fn store(mut a []int, index int, value int) { a[index] = value }\n')!
	scalar_array_generate(input, output, ['-shared', '-no-builtin', '-d', 'no_bounds_checking'])
	generated := os.read_file(output)!
	assert scalar_array_body(generated, 'store').contains('__internal_symbol_scalar_store(')
	helper := scalar_array_helper(generated, 'store')
	assert helper.contains('->data'), helper
	assert !helper.contains('array__set('), helper
}

fn test_user_array_push_call_keeps_its_qualified_function() {
	generated := scalar_array_library()!
	body := scalar_array_body(generated, 'scalar_callback__check_callback')
	assert body.contains('scalar_callback__array_push('), body
	assert !body.contains('_v_ap('), body
}

fn test_scalar_append_outside_main_has_a_typed_spare_capacity_path() {
	generated := scalar_array_library()!
	body := scalar_array_body(generated, 'scalar_library__append')
	assert body.contains('_v_ap('), body
	assert !body.contains('[]){'), body
}

fn test_user_generic_array_push_call_keeps_its_qualified_function() {
	generated := scalar_array_library()!
	body := scalar_array_body(generated, 'scalar_generic__check_generic_callback')
	assert body.contains('scalar_generic__array_push'), body
	assert !body.contains('_v_ap('), body
}

fn test_global_array_push_callback_keeps_its_call() {
	generated := scalar_array_global()!
	body := scalar_array_body(generated, 'scalar_global__check')
	assert body.contains('scalar_global__array_push('), body
	assert !body.contains('_v_ap('), body
	// An append lowered in that module is still an append, not a call of the global.
	appended := scalar_array_body(generated, 'scalar_global__append')
	assert appended.contains('_v_ap('), appended
	assert !appended.contains('scalar_global__array_push('), appended
}

fn scalar_array_helper(generated string, operation string) string {
	declaration := '#define __internal_symbol_scalar_${operation}('
	assert generated.contains(declaration), 'missing scalar ${operation} helper'
	return generated.all_after(declaration).all_before('\n')
}

fn scalar_array_body(generated string, name string) string {
	assert generated.contains('void ${name}('), 'missing generated function ${name}'
	return generated.all_after_last('void ${name}(').all_after('{').all_before('\n}').trim_space()
}
