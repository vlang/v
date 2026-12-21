module main

import os
import v.cmdexec

fn test_unused_const_arrays_keep_imported_defaults_addresses_and_runtime_initializers() {
	root := os.join_path(os.vtmp_dir(), 'unused_const_arrays_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'tables')) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'tables', 'tables.v'), 'module tables

const unused_table = [u8(91), 92, 93]!

@[markused]
const retained_table = [u8(29)]!

pub const used_table = [17, 23]!
const initializer_table = [31, 37]!

__global initialization_count = 0
const side_effect_only = seed()

fn seed() int {
	initialization_count++
	return initializer_table[0]
}

pub struct Holder {
pub:
	value int = used_table[1]
}

pub fn read() int { return used_table[0] }
pub fn calls() int { return initialization_count }
pub fn address() &int { return unsafe { &used_table[0] } }
') or { panic(err) }
	source := os.join_path(root, 'main.v')
	os.write_file(source, "module main
import tables

fn main() {
	assert tables.read() == 17
	assert tables.Holder{}.value == 23
	assert tables.calls() == 1
	address := tables.address()
	assert unsafe { *address } == 17
	println('ok')
}
") or { panic(err) }
	output := os.join_path(root, 'output.c')
	flags := ['-nocache', '-gc', 'none', '-enable-globals']
	generated := cmdexec.run(@VEXE, [...flags, '-o', output, source])
	assert generated.exit_code == 0, generated.output
	code := os.read_file(output) or { panic(err) }
	assert !code.contains('const u8 tables__unused_table['), code
	assert code.contains('const u8 tables__retained_table['), code
	assert code.contains('tables__used_table['), code
	assert code.contains('tables__initializer_table['), code
	assert code.contains('tables__side_effect_only = tables__seed();'), code
	result := cmdexec.run(@VEXE, [...flags, 'run', source])
	assert result.exit_code == 0, result.output
	assert result.output.trim_space().ends_with('\nok') || result.output.trim_space() == 'ok', result.output
	retained := cmdexec.run(@VEXE, [...flags, '-no-skip-unused', '-o', output, source])
	assert retained.exit_code == 0, retained.output
	all_code := os.read_file(output) or { panic(err) }
	assert all_code.contains('const u8 tables__unused_table['), '-no-skip-unused must preserve unused constant storage'
}

fn test_const_arrays_referenced_only_by_linked_native_code_are_preserved() {
	cc := os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'cc' }) or { return }
	root := os.join_path(os.vtmp_dir(), 'native_const_arrays_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'tables')) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'native_const_arrays' }\n") or { panic(err) }
	os.write_file(os.join_path(root, 'tables', 'tables.v'), 'module tables
pub const native_table = [i32(41), 43]!
pub fn touch() int { return 17 }
') or { panic(err) }
	// A C compiler that uses system headers (always on Windows) only sees the function
	// through this header: V emits no prototype for a `fn C.` that a header may declare.
	os.write_file(os.join_path(root, 'native.h'), 'int read_native_table(void);\n') or {
		panic(err)
	}
	native_source := os.join_path(root, 'native.c')
	os.write_file(native_source, 'extern const int tables__native_table[2];
int read_native_table(void) { return tables__native_table[1]; }
') or { panic(err) }
	native_object := os.join_path(root, 'native.o')
	compiled := cmdexec.run(cc, ['-c', native_source, '-o', native_object])
	assert compiled.exit_code == 0, compiled.output
	source := os.join_path(root, 'main.c.v')
	output := os.join_path(root, 'output.c')
	for mode in ['directive', '-cflags', '-ldflags'] {
		directive := if mode == 'directive' { '#flag @DIR/native.c\n' } else { '' }
		os.write_file(source, 'module main
import tables
${directive}
#include "@DIR/native.h"
fn C.read_native_table() i32
fn main() {
	assert tables.touch() == 17
	assert C.read_native_table() == 43
}
') or { panic(err) }
		mut flags := ['-nocache', '-gc', 'none', '-cc', cc, '-no-retry-compilation']
		if mode != 'directive' { flags << [mode, '"${native_object}"'] }
		generated := cmdexec.run(@VEXE, [...flags, '-o', output, source])
		assert generated.exit_code == 0, '${mode}: ${generated.output}'
		code := os.read_file(output) or { panic(err) }
		assert code.contains('const i32 tables__native_table['), '${mode}: missing native-only constant'
		result := cmdexec.run(@VEXE, [...flags, 'run', source])
		assert result.exit_code == 0, '${mode}: ${result.output}'
	}
}
