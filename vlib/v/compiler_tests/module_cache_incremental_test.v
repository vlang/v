import os
import v.compiler_tests.module_cache_fixture { begin_module_cache_tests, changed_module_cache_objects, compile_module_cache_project, create_module_cache_shipped_project, end_module_cache_tests, module_cache_artifact, module_cache_compiler, module_cache_object_hashes, run_cached_module_cache_project, run_module_cache_binary, write_module_cache_file }

fn testsuite_begin() {
	begin_module_cache_tests()
}

fn testsuite_end() {
	end_module_cache_tests()
}

fn test_incremental_program_cache_recompiles_real_main_logic() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_program_logic_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', "module main

import os

fn identity[T](value T) T {
\treturn value
}

fn message(value string) string {
\treturn identity(value)
}

fn main() {
\tprintln(message('before'))
}
")
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == 'before'

	write_module_cache_file(root, 'main.v', "module main

import os

fn identity[T](value T) T {
\treturn value
}

fn message(value string) string {
\treturn identity(value)
}

fn main() {
\tprintln(message('baseline'))
}
")
	baseline_output := os.join_path(root, 'baseline')
	compile_module_cache_project(v3_bin, cache_dir, main_file, baseline_output)
	assert run_module_cache_binary(baseline_output) == 'baseline'

	write_module_cache_file(root, 'main.v', "module main

import os

fn identity[T](value T) T {
\treturn value
}

fn message(value string) string {
\treturn identity(value)
}

fn main() {
\targ_count := os.args.len
\t$if macos {
\t\t_ = arg_count
\t}
\tprintln(message('snapshot logic'))
}
")
	snapshot_output := os.join_path(root, 'snapshot')
	compile_module_cache_project(v3_bin, cache_dir, main_file, snapshot_output)
	assert run_module_cache_binary(snapshot_output) == 'snapshot logic'

	write_module_cache_file(root, 'main.v', "module main

import os

fn identity[T](value T) T {
\treturn value
}

fn message(value string) string {
\treturn identity(value)
}

fn main() {
\targ_count := os.args.len
\t$if macos {
\t\t_ = arg_count
\t}
\tif arg_count > 0 {
\t\tprintln(message('after real logic'))
\t}
}
")
	incremental_output := os.join_path(root, 'incremental')
	incremental :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', incremental_output, main_file])
	assert incremental.exit_code == 0, incremental.output
	assert incremental.output.contains('check (incremental)'), incremental.output
	assert incremental.output.contains('cgen (incremental)'), incremental.output
	assert run_module_cache_binary(incremental_output) == 'after real logic'
}

fn test_incremental_program_cache_resolves_compile_signature_artifacts() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_compile_signature_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'cached/cached.v', 'module cached

pub fn value() int {
	return 40
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import cached

fn adjusted_value() int {
	return cached.value() + 1
}

fn main() {
	println(adjusted_value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '41'
	write_module_cache_file(root, 'main.v', 'module main

import cached

fn adjusted_value() int {
	return cached.value() + 2
}

fn main() {
	println(adjusted_value())
}
')
	baseline_output := os.join_path(root, 'baseline')
	baseline :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', baseline_output, main_file])
	assert baseline.exit_code == 0, baseline.output
	assert baseline.output.contains('check (incremental)'), baseline.output
	assert baseline.output.contains('cgen (incremental)'), baseline.output
	assert run_module_cache_binary(baseline_output) == '42'

	// Populate strict module objects without replacing main.v's non-strict snapshot.
	strict_seed_file := os.join_path(root, 'strict_seed.v')
	write_module_cache_file(root, 'strict_seed.v', 'module main

import cached

fn main() {
	println(cached.value())
}
')
	strict_seed_output := os.join_path(root, 'strict_seed')
	strict_seed :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-strict', '-o', strict_seed_output, strict_seed_file])
	assert strict_seed.exit_code == 0, strict_seed.output
	assert run_module_cache_binary(strict_seed_output) == '40'

	write_module_cache_file(root, 'main.v', 'module main

import cached

fn adjusted_value() int {
	return cached.value() + 3
}

fn main() {
	println(adjusted_value())
}
')
	strict_output := os.join_path(root, 'strict')
	strict :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-strict', '-o', strict_output, main_file])
	assert strict.exit_code == 0, strict.output
	assert strict.output.contains('check (incremental)'), strict.output
	assert strict.output.contains('cgen (incremental)'), strict.output
	assert run_module_cache_binary(strict_output) == '43'
}

fn test_incremental_program_cache_rebuilds_rejected_restored_body() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_rejected_body_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'cached/cached.v', 'module cached

pub fn label(value string) string {
	return value
}
')
	real_cc := os.find_abs_path_of_executable('cc') or { panic('system cc not found') }

	cache_dir := os.join_path(root, 'cache')
	main_file := os.join_path(root, 'main.v')
	output := os.join_path(root, 'app')
	for word in ['first', 'second', 'third'] {
		write_module_cache_file(root, 'main.v', "module main

import cached

fn label() string {
	return '${word}'
}

fn main() {
	println(cached.label(label()))
}
")
		reject := word == 'second'
		if reject {
			// Keep the C toolchain cacheable and put the duplicate type in the
			// stored main body, which stays unchanged across edits to label.
			bodies := os.walk_ext(cache_dir, '.c').filter(it.ends_with('.incremental.body.c'))
			assert bodies.len == 1, bodies.str()
			body := os.read_file(bodies[0]) or { panic(err) }
			main_definitions := body.split_into_lines().filter(it.starts_with('int main(')
				&& it.ends_with('{'))
			assert main_definitions.len == 1, body
			main_definition := main_definitions[0]
			rejected := main_definition + '\nstruct v3_recovery_probe { int value; };\nstruct v3_recovery_probe { int value; };'
			os.write_file(bodies[0], body.replace_once(main_definition, rejected)) or { panic(err) }
		}
		compiled := os.exec(['env', 'VFLAGS=', 'V3CACHE=${cache_dir}', 'V3_CACHE_TRACE=1',
			'V3_CACHE_DISABLE_INCREMENTAL=', v3_bin, '-no-retry-compilation', '-gc', 'none', '-cc',
			real_cc, '-show-timings', '-enable-globals', '-o', output, main_file])
		assert compiled.exit_code == 0, compiled.output
		assert compiled.output.count('the C compiler rejected the program main restored by the incremental cache') == int(reject), compiled.output
		assert run_module_cache_binary(output) == word
	}
}

fn test_incremental_program_cache_reuses_cached_module_objects() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_object_reuse_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'cached/cached.v', 'module cached

pub fn value() int {
	return 40
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import cached

fn adjusted_value() int {
	return cached.value() + 1
}

fn main() {
	println(adjusted_value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	// The module cache follows the system C compiler: a bundled TCC builds without it.
	first :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', first_output, main_file])
	assert first.exit_code == 0, first.output
	assert run_module_cache_binary(first_output) == '41'
	write_module_cache_file(root, 'main.v', 'module main

import cached

fn adjusted_value() int {
	return cached.value() + 2
}

fn main() {
	println(adjusted_value())
}
')
	incremental_output := os.join_path(root, 'incremental')
	incremental :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', 'V3_CACHE_TRACE=1', v3_bin, '-cc', 'cc',
			'-show-timings', '-enable-globals', '-v', '-cc', 'cc', '-o', incremental_output, main_file])
	assert incremental.exit_code == 0, incremental.output
	assert incremental.output.contains('check (incremental)'), incremental.output
	assert incremental.output.contains('cgen (incremental)'), incremental.output
	// The objects of the modules were compiled with the program's wrappers and panic
	// frames. A lookup that leaves those out finds no object, and compiles the
	// program and every module again.
	assert !incremental.output.contains('V3 module cache object miss'), incremental.output
	assert !incremental.output.contains('check (parallel)'), incremental.output
	assert run_module_cache_binary(incremental_output) == '42'
}

fn test_module_cache_keeps_programs_that_use_the_closure_runtime() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_closure_runtime_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

fn make_adder(n int) fn (int) int {
	return fn [n] (x int) int {
		return x + n
	}
}

fn main() {
	add := make_adder(2)
	println(add(40))
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	// The module cache follows the system C compiler: a bundled TCC builds without it.
	first :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', 'V3_CACHE_TRACE=1', v3_bin, '-cc', 'cc',
			'-show-timings', '-enable-globals', '-v', '-cc', 'cc', '-o', first_output, main_file])
	assert first.exit_code == 0, first.output
	assert !first.output.contains('V3 module cache fallback'), first.output
	assert run_module_cache_binary(first_output) == '42'

	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', 'V3_CACHE_TRACE=1', v3_bin, '-cc', 'cc',
			'-show-timings', '-enable-globals', '-v', '-cc', 'cc', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert !second.output.contains('V3 module cache fallback'), second.output
	assert second.output.contains('check (cached)'), second.output
	assert second.output.contains('cgen (cached)'), second.output
	assert run_module_cache_binary(second_output) == '42'
}

fn test_main_native_header_bypasses_incremental_program_cache() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_incremental_main_native_insert_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'native.h', 'static inline int native_value(void) {
	return 40;
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

#insert "@DIR/native.h"

fn C.native_value() int

fn adjusted_value() int {
	return C.native_value() + 1
}

fn main() {
	println(adjusted_value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '41'
	write_module_cache_file(root, 'main.v', 'module main

#insert "@DIR/native.h"

fn C.native_value() int

fn adjusted_value() int {
	return C.native_value() + 2
}

fn main() {
	println(adjusted_value())
}
')
	incremental_output := os.join_path(root, 'incremental')
	incremental :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', incremental_output, main_file])
	assert incremental.exit_code == 0, incremental.output
	assert !incremental.output.contains('check (incremental)'), incremental.output
	assert !incremental.output.contains('cgen (incremental)'), incremental.output
	assert run_module_cache_binary(incremental_output) == '42'
}

fn test_incremental_program_cache_emits_new_body_support_typedefs() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_body_support_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

fn add_one(value int) int {
	return value + 1
}

fn calculated_value() int {
	return add_one(0)
}

fn main() {
	println(calculated_value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '1'

	write_module_cache_file(root, 'main.v', 'module main

fn add_one(value int) int {
	return value + 1
}

fn calculated_value() int {
	return add_one(1)
}

fn main() {
	println(calculated_value())
}
')
	baseline_output := os.join_path(root, 'baseline')
	compile_module_cache_project(v3_bin, cache_dir, main_file, baseline_output)
	assert run_module_cache_binary(baseline_output) == '2'

	write_module_cache_file(root, 'main.v', 'module main

fn add_one(value int) int {
	return value + 1
}

fn calculated_value() int {
	values := [2]int{init: 40}
	return add_one(values[0] + 1)
}

fn main() {
	println(calculated_value())
}
')
	fixed_array_output := os.join_path(root, 'fixed_array')
	fixed_array :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', fixed_array_output, main_file])
	assert fixed_array.exit_code == 0, fixed_array.output
	assert fixed_array.output.contains('cgen (incremental)'), fixed_array.output
	assert run_module_cache_binary(fixed_array_output) == '42'

	write_module_cache_file(root, 'main.v', 'module main

fn add_one(value int) int {
	return value + 1
}

fn calculated_value() int {
	values := [2]int{init: 41}
	callback := add_one
	return callback(values[0])
}

fn main() {
	println(calculated_value())
}
')
	fn_pointer_output := os.join_path(root, 'fn_pointer')
	fn_pointer :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', fn_pointer_output, main_file])
	assert fn_pointer.exit_code == 0, fn_pointer.output
	assert fn_pointer.output.contains('cgen (incremental)'), fn_pointer.output
	assert run_module_cache_binary(fn_pointer_output) == '42'
}

fn test_incremental_program_cache_adds_println_to_main() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_add_println_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

fn main() {}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == ''

	write_module_cache_file(root, 'main.v', 'module main

fn main() {
	value := 1
	_ = value
}
')
	baseline_output := os.join_path(root, 'baseline')
	compile_module_cache_project(v3_bin, cache_dir, main_file, baseline_output)
	assert run_module_cache_binary(baseline_output) == ''

	write_module_cache_file(root, 'main.v', "module main

fn main() {
	message := 'haha'
	println(message)
}
")
	incremental_output := os.join_path(root, 'incremental')
	incremental :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', incremental_output, main_file])
	assert incremental.exit_code == 0, incremental.output
	assert incremental.output.contains('check (incremental)'), incremental.output
	assert incremental.output.contains('cgen (incremental)'), incremental.output
	assert run_module_cache_binary(incremental_output) == 'haha'
}

fn test_incremental_program_cache_materializes_new_generic_type_argument() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_generic_type_arg_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'generic/generic.v', 'module generic

fn pass[T](value T) T {
	return value
}

pub struct Box[T] {
pub:
	value T
}

pub fn identity[T](value T) T {
	return pass[T](value)
}

pub fn boxed[T](value T) Box[T] {
	return Box[T]{
		value: value
	}
}
')
	// Keep selector syntax in every snapshot so the conservative closure-runtime
	// import does not change while the generic type argument is being tested.
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import generic

fn value() int {
	_ = generic.boxed[int](1).value
	return generic.identity[int](40)
}

fn main() {
	println(value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '40'

	write_module_cache_file(root, 'main.v', 'module main

import generic

fn value() int {
	_ = generic.boxed[int](1).value
	return generic.identity[int](41)
}

fn main() {
	println(value())
}
')
	baseline_output := os.join_path(root, 'baseline')
	compile_module_cache_project(v3_bin, cache_dir, main_file, baseline_output)
	assert run_module_cache_binary(baseline_output) == '41'

	write_module_cache_file(root, 'main.v', 'module main

import generic

fn value() int {
	_ = generic.boxed[int](1).value
	return generic.identity[int](42)
}

fn main() {
	println(value())
}
')
	incremental_output := os.join_path(root, 'incremental')
	incremental :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', incremental_output, main_file])
	assert incremental.exit_code == 0, incremental.output
	assert incremental.output.contains('check (incremental)'), incremental.output
	assert incremental.output.contains('monomorphize (incremental)'), incremental.output
	assert incremental.output.contains('cgen (incremental)'), incremental.output
	assert run_module_cache_binary(incremental_output) == '42'

	write_module_cache_file(root, 'main.v', 'module main

import generic

fn value() int {
	_ = generic.boxed[int](1).value
	return int(generic.identity[i64](43))
}

fn main() {
	println(value())
}
')
	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert second.output.contains('check (incremental)'), second.output
	assert second.output.contains('monomorphize (incremental)'), second.output
	assert second.output.contains('cgen (incremental)'), second.output
	assert run_module_cache_binary(second_output) == '43'

	write_module_cache_file(root, 'main.v', 'module main

import generic

fn value() int {
	return int(generic.boxed[i64](44).value)
}

fn main() {
	println(value())
}
')
	struct_output := os.join_path(root, 'struct')
	struct_result :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', struct_output, main_file])
	assert struct_result.exit_code == 0, struct_result.output
	assert struct_result.output.contains('check (incremental)'), struct_result.output
	assert struct_result.output.contains('monomorphize (incremental)'), struct_result.output
	assert struct_result.output.contains('cgen (incremental)'), struct_result.output
	assert run_module_cache_binary(struct_output) == '44'
}

fn test_incremental_program_cache_materializes_new_generic_struct_type() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_generic_struct_type_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'generic/generic.v', 'module generic

pub struct Box[T] {
pub:
	value T
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import generic

fn value() i64 {
	return i64(generic.Box[int]{
		value: 40
	}.value)
}

fn main() {
	println(value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '40'

	write_module_cache_file(root, 'main.v', 'module main

import generic

fn value() i64 {
	return generic.Box[i64]{
		value: 41
	}.value
}

fn main() {
	println(value())
}
')
	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert second.output.contains('monomorphize (incremental)'), second.output
	assert second.output.contains('cgen (incremental)'), second.output
	assert run_module_cache_binary(second_output) == '41'
}

fn test_incremental_program_cache_falls_back_for_newly_reachable_function() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_program_reachability_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', "module main

fn newly_reachable() string {
	return 'called'
}

fn main() {
	println('before')
}
")
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == 'before'

	write_module_cache_file(root, 'main.v', "module main

fn newly_reachable() string {
	return 'called'
}

fn main() {
	println(newly_reachable())
}
")
	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert !second.output.contains('cgen (incremental)'), second.output
	assert run_module_cache_binary(second_output) == 'called'
}

fn test_incremental_program_cache_reuses_cached_stringifier() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_stringifier_reachability_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', "module main

struct Value {
	n int
}

fn (value Value) str() string {
	return 'value \${value.n}'
}

fn main() {
	println('before')
}
")
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == 'before'

	write_module_cache_file(root, 'main.v', "module main

struct Value {
	n int
}

fn (value Value) str() string {
	return 'value \${value.n}'
}

fn main() {
	value := Value{
		n: 42
	}
	println('\${value}')
}
")
	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert second.output.contains('cgen (incremental)'), second.output
	assert run_module_cache_binary(second_output) == 'value 42'
}

fn test_incremental_program_cache_falls_back_for_newly_reachable_non_main_function() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_non_main_reachability_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'v.mod', "Module {
	name: 'incremental_non_main_reachability'
	subdirs: ['worker']
}
")
	write_module_cache_file(root, 'worker/worker.v', "module worker

fn newly_reachable() string {
	return 'called'
}

pub fn value() string {
	return 'before'
}
")
	write_module_cache_file(root, 'main.v', 'module main

import worker

fn main() {
	println(worker.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, root, first_output)
	assert run_module_cache_binary(first_output) == 'before'

	write_module_cache_file(root, 'worker/worker.v', "module worker

fn newly_reachable() string {
	return 'called'
}

pub fn value() string {
	return newly_reachable()
}
")
	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, root])
	assert second.exit_code == 0, second.output
	assert !second.output.contains('cgen (incremental)'), second.output
	assert run_module_cache_binary(second_output) == 'called'
}

fn test_incremental_program_cache_falls_back_for_new_interface_dispatch() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_interface_dispatch_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', "module main

interface Speaker {
	speak() string
}

struct Dog {}

fn (_ Dog) speak() string {
	return 'woof'
}

fn main() {
	println('before')
}
")
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == 'before'

	write_module_cache_file(root, 'main.v', "module main

interface Speaker {
	speak() string
}

struct Dog {}

fn (_ Dog) speak() string {
	return 'woof'
}

fn main() {
	speaker := Speaker(Dog{})
	println(speaker.speak())
}
")
	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert !second.output.contains('cgen (incremental)'), second.output
	assert run_module_cache_binary(second_output) == 'woof'
}

fn test_incremental_program_cache_invalidates_for_top_level_statement_change() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_top_level_stmt_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'println(1)\n')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '1'

	write_module_cache_file(root, 'main.v', 'println(2)\n')
	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert !second.output.contains('cgen (cached)'), second.output
	assert run_module_cache_binary(second_output) == '2'
}

fn test_incremental_program_cache_preserves_top_level_statement_order() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_top_level_order_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', "println('cold first')\nprintln('cold second')\n")
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == 'cold first\ncold second'

	write_module_cache_file(root, 'main.v', "println('first')\nprintln('second')\n")
	baseline_output := os.join_path(root, 'baseline')
	compile_module_cache_project(v3_bin, cache_dir, main_file, baseline_output)
	assert run_module_cache_binary(baseline_output) == 'first\nsecond'

	write_module_cache_file(root, 'main.v', "println('second')\nprintln('first')\n")
	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert !second.output.contains('cgen (cached)'), second.output
	assert run_module_cache_binary(second_output) == 'second\nfirst'
}

fn test_incremental_program_cache_invalidates_for_function_attribute_change() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_function_attribute_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

@[noreturn]
fn stop() {
	exit(0)
}

fn value() int {
	stop()
}

fn main() {}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)

	write_module_cache_file(root, 'main.v', 'module main

fn stop() {
	exit(0)
}

fn value() int {
	stop()
}

fn main() {}
')
	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code != 0, second.output
	assert second.output.contains('missing return'), second.output
	assert !second.output.contains('check (incremental)'), second.output
}

fn test_incremental_program_cache_invalidates_for_reflected_declaration_attribute_change() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_reflected_attribute_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

@["first"]
struct Tagged {}

fn main() {
	$for attr in Tagged.attributes {
		println(attr.name)
	}
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == 'first'

	write_module_cache_file(root, 'main.v', 'module main

@["second"]
struct Tagged {}

fn main() {
	$for attr in Tagged.attributes {
		println(attr.name)
	}
}
')
	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert !second.output.contains('check (incremental)'), second.output
	assert run_module_cache_binary(second_output) == 'second'
}

fn test_incremental_program_cache_preserves_global_initializer_order() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_global_order_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

__global trace int
__global first = record(1)
__global second = record(2)

fn record(value int) int {
	trace = trace * 10 + value
	return value
}

fn main() {
	println(trace)
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '12'

	write_module_cache_file(root, 'main.v', 'module main

__global trace int
__global second = record(2)
__global first = record(1)

fn record(value int) int {
	trace = trace * 10 + value
	return value
}

fn main() {
	println(trace)
}
')
	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert !second.output.contains('cgen (cached)'), second.output
	assert run_module_cache_binary(second_output) == '21'
}

fn test_incremental_program_cache_preserves_runtime_const_initializer_order() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_runtime_const_order_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

const first_runtime_const = record_runtime_const("first", 1)
const second_runtime_const = record_runtime_const("second", 2)

fn record_runtime_const(label string, value int) int {
	println(label)
	return value
}

fn main() {
	println(first_runtime_const + second_runtime_const)
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == 'first\nsecond\n3'

	write_module_cache_file(root, 'main.v', 'module main

const second_runtime_const = record_runtime_const("second", 2)
const first_runtime_const = record_runtime_const("first", 1)

fn record_runtime_const(label string, value int) int {
	println(label)
	return value
}

fn main() {
	println(first_runtime_const + second_runtime_const)
}
')
	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert !second.output.contains('cgen (cached)'), second.output
	assert run_module_cache_binary(second_output) == 'second\nfirst\n3'
}

fn test_cgen_cache_invalidates_for_resolved_dynamic_flag_change() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_dynamic_c_flag_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'old.c', 'int v3_dynamic_flag_value(void) { return 1; }\n')
	old_object := os.join_path(root, 'old.o')
	old_cc := os.exec(['cc', '-c', '-o', '${old_object}', os.join_path(root, 'old.c')])
	assert old_cc.exit_code == 0, old_cc.output
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', "module main

#flag \$first_existing('@DIR/new.o', '@DIR/old.o')

fn C.v3_dynamic_flag_value() int

fn main() {
	println(C.v3_dynamic_flag_value())
}
")
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '1'

	write_module_cache_file(root, 'new.c', 'int v3_dynamic_flag_value(void) { return 2; }\n')
	new_object := os.join_path(root, 'new.o')
	new_cc := os.exec(['cc', '-c', '-o', '${new_object}', os.join_path(root, 'new.c')])
	assert new_cc.exit_code == 0, new_cc.output
	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert !second.output.contains('cgen (cached)'), second.output
	assert run_module_cache_binary(second_output) == '2'
}

fn test_cached_dev_tcc_bypasses_native_source_link_flags() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_cached_dev_native_link_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'v.mod', "Module { name: 'cached_dev_native_link' }\n")
	write_module_cache_file(root, 'native.m',
		'int v3_cached_dev_native_value(void) { return 73; }\n')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

#flag @VMODROOT/native.m

fn C.v3_cached_dev_native_value() int

fn main() {
	println(C.v3_cached_dev_native_value())
}
')
	cache_dir := os.join_path(root, 'cache')
	output := os.join_path(root, 'output')
	compile :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-show-timings', '-enable-globals',
			'-o', output, main_file])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('tcc.exe'), compile.output
	assert run_module_cache_binary(output) == '73'
}

fn test_cached_standalone_links_plain_c_source_flags() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_cached_dev_c_source_link_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'v.mod', "Module { name: 'cached_dev_c_source_link' }\n")
	write_module_cache_file(root, 'helper.c', 'int v3_cached_dev_c_source_value(void) {
	return 79;
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

#flag @VMODROOT/helper.c

fn C.v3_cached_dev_c_source_value() int

fn main() {
	println(C.v3_cached_dev_c_source_value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	first :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-showcc', '-show-timings',
			'-enable-globals', '-o', first_output, main_file])
	assert first.exit_code == 0, first.output
	assert first.output.contains('> cc '), first.output
	assert !first.output.contains('tcc.exe'), first.output
	assert run_module_cache_binary(first_output) == '79'

	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-showcc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert second.output.contains('> cc '), second.output
	assert !second.output.contains('tcc.exe'), second.output
	assert run_module_cache_binary(second_output) == '79'
}

fn test_cached_standalone_links_forced_c_source_operands() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_cached_dev_forced_c_source_link_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'v.mod', "Module { name: 'cached_dev_forced_c_source_link' }\n")
	write_module_cache_file(root, 'helper', 'int v3_cached_dev_forced_c_source_value(void) {
	return 83;
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

#flag -x c @VMODROOT/helper -x none

fn C.v3_cached_dev_forced_c_source_value() int

fn main() {
	println(C.v3_cached_dev_forced_c_source_value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	first :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-showcc', '-show-timings',
			'-enable-globals', '-o', first_output, main_file])
	assert first.exit_code == 0, first.output
	assert first.output.contains('> cc '), first.output
	assert !first.output.contains('tcc.exe'), first.output
	assert run_module_cache_binary(first_output) == '83'

	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-showcc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert second.output.contains('> cc '), second.output
	assert !second.output.contains('tcc.exe'), second.output
	assert run_module_cache_binary(second_output) == '83'
}

fn test_incremental_program_cache_synthesizes_new_sum_equality_helpers() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_sum_eq_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

type Value = int | string

fn equal_values(left Value, right Value) bool {
	_ = left
	_ = right
	return true
}

fn main() {
	println(equal_values(Value(1), Value(1)))
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == 'true'

	write_module_cache_file(root, 'main.v', 'module main

type Value = int | string

fn equal_values(left Value, right Value) bool {
	_ = left
	_ = right
	return false
}

fn main() {
	println(equal_values(Value(1), Value(1)))
}
')
	baseline_output := os.join_path(root, 'baseline')
	compile_module_cache_project(v3_bin, cache_dir, main_file, baseline_output)
	assert run_module_cache_binary(baseline_output) == 'false'

	write_module_cache_file(root, 'main.v', 'module main

type Value = int | string

fn equal_values(left Value, right Value) bool {
	return left == right
}

fn main() {
	println(equal_values(Value(1), Value(1)))
}
')
	incremental_output := os.join_path(root, 'incremental')
	incremental :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', incremental_output, main_file])
	assert incremental.exit_code == 0, incremental.output
	assert incremental.output.contains('transform (incremental)'), incremental.output
	assert incremental.output.contains('cgen (incremental)'), incremental.output
	assert run_module_cache_binary(incremental_output) == 'true'
}

fn test_native_static_function_bypasses_module_cache() {
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_cached_native_static_fn_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'native/native.v', 'module native

#include "@DIR/native.c"

fn C.native_static_value() int

pub fn value() int {
	return C.native_static_value()
}
')
	write_module_cache_file(root, 'native/native.c', 'static int native_static_helper(void) {
	return 42;
}

int native_static_value(void) {
	return native_static_helper();
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import native

fn main() {
	println(native.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	native_header := module_cache_artifact(cache_dir, 'native_', '.vh')
	assert native_header.len == 0

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
}

fn test_native_source_bypass_preserves_cross_module_prototype() {
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_cached_native_cross_module_fn_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'owner/owner.v', 'module owner

#include "@DIR/owner.c"

pub fn marker() int {
	return 1
}
')
	write_module_cache_file(root, 'owner/owner.c', 'int shared_native_value(void) {
	return 41;
}
')
	write_module_cache_file(root, 'caller/caller.v', 'module caller

import owner

fn C.shared_native_value() int

pub fn value() int {
	return C.shared_native_value() + owner.marker()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import caller

fn main() {
	println(caller.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	assert module_cache_artifact(cache_dir, 'owner_', '.o').len == 0
	assert module_cache_artifact(cache_dir, 'caller_', '.o').len == 0

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
}

fn test_native_macro_include_bypass_follow_transitive_headers() {
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_cached_native_transitive_type_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'owner/owner.v', 'module owner

#flag -DV3_USE_NATIVE_TYPE_A
#include "@DIR/owner.h"

pub fn marker() int {
	return 1
}
')
	write_module_cache_file(root, 'owner/types_a.h', '#define V3_NATIVE_INITIAL_VALUE 41
typedef struct {
	int value;
} V3TransitiveNativeType;
')
	write_module_cache_file(root, 'owner/types_b.h', 'typedef struct {
	int inactive;
} V3InactiveNativeType;
')
	write_module_cache_file(root, 'owner/owner.h', '#ifdef V3_USE_NATIVE_TYPE_A
#define V3_NATIVE_TYPES_HEADER "types_a.h"
#else
#define V3_NATIVE_TYPES_HEADER "types_b.h"
#endif
#include V3_NATIVE_TYPES_HEADER

static inline V3TransitiveNativeType make_transitive_native_value(void) {
	return (V3TransitiveNativeType){V3_NATIVE_INITIAL_VALUE};
}

static inline int read_transitive_native_value(V3TransitiveNativeType value) {
	return value.value;
}
')
	write_module_cache_file(root, 'caller/caller.v', 'module caller

import owner

fn C.make_transitive_native_value() C.V3TransitiveNativeType
fn C.read_transitive_native_value(C.V3TransitiveNativeType) int

pub fn value() int {
	return C.read_transitive_native_value(C.make_transitive_native_value()) + owner.marker()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import caller

fn main() {
	println(caller.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	// Macro-expanded includes are opaque to the shipped native-input scanner.
	assert module_cache_artifact(cache_dir, 'owner_', '.o').len == 0
	assert module_cache_artifact(cache_dir, 'caller_', '.o').len == 0

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
	header_path := os.join_path(root, 'owner', 'types_a.h')
	header := os.read_file(header_path) or { panic(err) }
	os.write_file(header_path, header.replace('V3_NATIVE_INITIAL_VALUE 41', 'V3_NATIVE_INITIAL_VALUE 51')) or { panic(err) }
	third_output := os.join_path(root, 'third')
	compile_module_cache_project(v3_bin, cache_dir, main_file, third_output)
	assert run_module_cache_binary(third_output) == '52'
}

fn test_cached_native_type_declarations_propagate_recursive_branch_ambiguity() {
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_cached_recursive_branch_ambiguity_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'owner/owner.v', 'module owner

#include "@DIR/owner.c"

pub fn marker() int {
	return 1
}
')
	write_module_cache_file(root, 'owner/choose_a.h',
		'#define V3_RECURSIVE_BRANCH_TYPES "types_a.h"\n')
	write_module_cache_file(root, 'owner/choose_b.h',
		'#define V3_RECURSIVE_BRANCH_TYPES "types_b.h"\n')
	write_module_cache_file(root, 'owner/types_a.h', 'typedef struct {
	int value;
} V3RecursiveBranchType;
')
	write_module_cache_file(root, 'owner/types_b.h', 'typedef struct {
	int inactive;
} V3InactiveRecursiveBranchType;
')
	write_module_cache_file(root, 'owner/owner.c', '#ifdef __LINE__
#include "choose_a.h"
#else
#include "choose_b.h"
#endif
#include V3_RECURSIVE_BRANCH_TYPES

V3RecursiveBranchType v3_make_recursive_branch_value(void) {
	return (V3RecursiveBranchType){41};
}

int v3_read_recursive_branch_value(V3RecursiveBranchType value) {
	return value.value;
}
')
	write_module_cache_file(root, 'caller/caller.v', 'module caller

import owner

fn C.v3_make_recursive_branch_value() C.V3RecursiveBranchType
fn C.v3_read_recursive_branch_value(C.V3RecursiveBranchType) int

pub fn value() int {
	return C.v3_read_recursive_branch_value(C.v3_make_recursive_branch_value()) + owner.marker()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import caller

fn main() {
	println(caller.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	assert module_cache_artifact(cache_dir, 'owner_', '.o').len == 0
	assert module_cache_artifact(cache_dir, 'caller_', '.o').len == 0

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
}

fn test_inserted_header_root_types_bypass_module_cache() {
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_cached_inserted_header_type_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'owner/owner.v', 'module owner

#insert "@DIR/native.h"

@[typedef]
struct C.V3InsertedHeaderType {
	value int
}

fn C.v3_inserted_header_make() C.V3InsertedHeaderType

pub fn make() C.V3InsertedHeaderType {
	return C.v3_inserted_header_make()
}

pub fn read(value C.V3InsertedHeaderType) int {
	return value.value
}
')
	write_module_cache_file(root, 'owner/native.h', 'typedef struct {
	int value;
} V3InsertedHeaderType;

static inline V3InsertedHeaderType v3_inserted_header_make(void) {
	return (V3InsertedHeaderType){41};
}
')
	write_module_cache_file(root, 'caller/caller.v', 'module caller

import owner

pub fn value() int {
	value := owner.make()
	return owner.read(value) + 1
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import caller

fn main() {
	println(caller.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	assert module_cache_artifact(cache_dir, 'owner_', '.o') == ''
	assert module_cache_artifact(cache_dir, 'caller_', '.o') == ''

	first_hashes := module_cache_object_hashes(cache_dir)
	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
	assert changed_module_cache_objects(first_hashes, module_cache_object_hashes(cache_dir)).len == 0
}

fn test_private_native_type_groups_bypass_module_cache() {
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_cached_grouped_native_type_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	dep_path := os.join_path(root, 'owner', 'dep.h').replace('\\', '/')
	write_module_cache_file(root, 'owner/owner.v', 'module owner

#define V3_GROUPED_DEP "${dep_path}"
#define V3_GROUPED_DEP_ALIAS V3_GROUPED_DEP
#define V3_GROUPED_OWNER_IMPL
#insert "@DIR/native.h"

pub fn marker() {}
')
	write_module_cache_file(root, 'owner/dep.h',
		'/* resolved recursively by the C preprocessor */\n')
	write_module_cache_file(root, 'owner/native.h', '#include V3_GROUPED_DEP_ALIAS

typedef struct V3GroupedPrivate V3GroupedPrivate;

#ifdef V3_GROUPED_OWNER_IMPL
struct V3GroupedPrivate {
	int value;
};
static int v3_grouped_owner_state = 1;
int v3_grouped_owner_value(void) {
	return v3_grouped_owner_state;
}
#endif
')
	write_module_cache_file(root, 'consumer/consumer.v', 'module consumer

import owner

#define V3_GROUPED_CONSUMER_IMPL
#insert "@DIR/native.h"

fn C.v3_grouped_consumer_value() int

pub fn value() int {
	owner.marker()
	return C.v3_grouped_consumer_value()
}
')
	write_module_cache_file(root, 'consumer/native.h', '#ifdef V3_GROUPED_CONSUMER_IMPL
static int v3_grouped_consumer_value(void) {
	V3GroupedPrivate value = {41};
	return value.value + v3_grouped_owner_value();
}
#endif
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import consumer

fn main() {
	println(consumer.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	assert module_cache_artifact(cache_dir, 'consumer_', '.o').len == 0
	assert module_cache_artifact(cache_dir, 'owner_', '.o').len == 0

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
}

fn test_macro_declared_native_types_bypass_module_cache() {
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_cached_macro_native_type_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'owner/owner.v', 'module owner

#insert "@DIR/native.h"

@[typedef]
struct C.V3MacroNativeType {
	value int
}

fn C.v3_macro_type_make() C.V3MacroNativeType

pub fn make() C.V3MacroNativeType {
	return C.v3_macro_type_make()
}

pub fn read(value C.V3MacroNativeType) int {
	return value.value
}
')
	write_module_cache_file(root, 'owner/native.h', '#define V3_DECLARE_NATIVE_TYPE(name) typedef struct { int value; } name
V3_DECLARE_NATIVE_TYPE(V3MacroNativeType);

static inline V3MacroNativeType v3_macro_type_make(void) {
	return (V3MacroNativeType){41};
}
')
	write_module_cache_file(root, 'caller/caller.v', 'module caller

import owner

pub fn value() int {
	value := owner.make()
	return owner.read(value) + 1
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import caller

fn main() {
	println(caller.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	assert module_cache_artifact(cache_dir, 'owner_', '.o') == ''
	assert module_cache_artifact(cache_dir, 'caller_', '.o') == ''

	first_hashes := module_cache_object_hashes(cache_dir)
	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
	assert changed_module_cache_objects(first_hashes, module_cache_object_hashes(cache_dir)).len == 0
}

fn test_native_macro_include_bypass_use_preceding_root_macros() {
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_cached_preceding_root_macro_type_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'owner/owner.v', 'module owner

#insert "@DIR/config.h"
#include "@DIR/owner.h"

pub fn marker() int {
	return 1
}
')
	write_module_cache_file(root, 'owner/config.h', '#define V3_PRECEDING_TYPES_HEADER "types.h"\n')
	write_module_cache_file(root, 'owner/types.h', '#define V3_NATIVE_INITIAL_VALUE 41
typedef struct {
	int value;
} V3PrecedingRootType;
')
	write_module_cache_file(root, 'owner/owner.h', '#include V3_PRECEDING_TYPES_HEADER

static inline V3PrecedingRootType v3_make_preceding_root_value(void) {
	return (V3PrecedingRootType){V3_NATIVE_INITIAL_VALUE};
}

static inline int v3_read_preceding_root_value(V3PrecedingRootType value) {
	return value.value;
}
')
	write_module_cache_file(root, 'caller/caller.v', 'module caller

import owner

fn C.v3_make_preceding_root_value() C.V3PrecedingRootType
fn C.v3_read_preceding_root_value(C.V3PrecedingRootType) int

pub fn value() int {
	return C.v3_read_preceding_root_value(C.v3_make_preceding_root_value()) + owner.marker()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import caller

fn main() {
	println(caller.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	// Macro-expanded includes are opaque to the shipped native-input scanner.
	assert module_cache_artifact(cache_dir, 'owner_', '.o').len == 0
	assert module_cache_artifact(cache_dir, 'caller_', '.o').len == 0

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
	header_path := os.join_path(root, 'owner', 'types.h')
	header := os.read_file(header_path) or { panic(err) }
	os.write_file(header_path, header.replace('V3_NATIVE_INITIAL_VALUE 41', 'V3_NATIVE_INITIAL_VALUE 51')) or { panic(err) }
	third_output := os.join_path(root, 'third')
	compile_module_cache_project(v3_bin, cache_dir, main_file, third_output)
	assert run_module_cache_binary(third_output) == '52'
}

fn test_unknown_native_header_branches_bypass_module_cache() {
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_cached_native_repeated_branch_type_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'owner/owner.v', 'module owner

#include "@DIR/owner.h"

pub fn marker() int {
	return 1
}
')
	write_module_cache_file(root, 'owner/types.h', 'typedef struct {
	int value;
} V3RepeatedBranchNativeType;
')
	write_module_cache_file(root, 'owner/owner.h', '#ifdef V3_UNKNOWN_NATIVE_TYPE_BRANCH
#include "types.h"
#else
#include "types.h"
#endif

static inline V3RepeatedBranchNativeType make_repeated_branch_native_value(void) {
	return (V3RepeatedBranchNativeType){41};
}

static inline int read_repeated_branch_native_value(V3RepeatedBranchNativeType value) {
	return value.value;
}
')
	write_module_cache_file(root, 'caller/caller.v', 'module caller

import owner

fn C.make_repeated_branch_native_value() C.V3RepeatedBranchNativeType
fn C.read_repeated_branch_native_value(C.V3RepeatedBranchNativeType) int

pub fn value() int {
	return C.read_repeated_branch_native_value(C.make_repeated_branch_native_value()) + owner.marker()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import caller

fn main() {
	println(caller.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	assert module_cache_artifact(cache_dir, 'owner_', '.o') == ''
	assert module_cache_artifact(cache_dir, 'caller_', '.o') == ''

	first_hashes := module_cache_object_hashes(cache_dir)
	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
	assert changed_module_cache_objects(first_hashes, module_cache_object_hashes(cache_dir)).len == 0
}

fn test_native_source_bypass_includes_root_once() {
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_cached_native_root_include_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'native/native.v', 'module native

#include "@DIR/root.c"

fn C.native_nested_value() int

pub fn value() int {
	return C.native_nested_value()
}
')
	write_module_cache_file(root, 'native/root.c', '#include "helper.h"
#include "nested.c"

int native_nested_value(void) {
	return nested_static_value() + header_static_value() - 1;
}
')
	write_module_cache_file(root, 'native/helper.h', 'static int header_static_value(void) {
	return 1;
}
')
	write_module_cache_file(root, 'native/nested.c', 'static int nested_static_value(void) {
	return 42;
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import native

fn main() {
	println(native.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	assert module_cache_artifact(cache_dir, 'native_', '.o').len == 0

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
}

fn test_native_source_bypass_preserves_directive_context() {
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_cached_native_directive_context_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'native/native.v', 'module native

#define V3_NATIVE_CONTEXT_VALUE 84
#if defined(V3_NATIVE_CONTEXT_VALUE)
#include "@DIR/native.c"
#endif
#undef V3_NATIVE_CONTEXT_VALUE

fn C.native_context_value() int

pub fn value() int {
	return C.native_context_value()
}
')
	write_module_cache_file(root, 'native/native.c', '#ifndef V3_NATIVE_CONTEXT_VALUE
#error "native source lost its directive context"
#endif

static int native_context_helper(void) {
	return V3_NATIVE_CONTEXT_VALUE / 2;
}

int native_context_value(void) {
	return native_context_helper();
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import native

fn main() {
	println(native.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	assert module_cache_artifact(cache_dir, 'native_', '.o').len == 0

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
}

fn test_cached_dev_dylib_invalidates_for_named_static_archive_change() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_cached_dev_named_archive_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	library_dir := os.join_path(root, 'archive')
	os.mkdir_all(library_dir) or { panic(err) }
	library_source := os.join_path(library_dir, 'value.c')
	library_object := os.join_path(library_dir, 'value.o')
	library := os.join_path(library_dir, 'libcachedvalue.a')
	write_module_cache_file(root, 'archive/value.c', 'int cached_archive_value(void) {
	return 1;
}
')
	first_cc :=
		os.exec(['cc', '-c', '-o', '${library_object}', library_source])
	assert first_cc.exit_code == 0, first_cc.output
	first_ar := os.exec(['ar', 'rcs', '${library}', '${library_object}'])
	assert first_ar.exit_code == 0, first_ar.output
	write_module_cache_file(root, 'archive/archive.v', 'module archive

#flag -L@DIR
#flag -lcachedvalue

fn C.cached_archive_value() int

pub fn value() int {
	return C.cached_archive_value()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import archive

fn main() {
	println(archive.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	assert run_cached_module_cache_project(v3_bin, cache_dir, main_file) == '1'
	assert run_cached_module_cache_project(v3_bin, cache_dir, main_file) == '1'

	write_module_cache_file(root, 'archive/value.c', 'int cached_archive_value(void) {
	return 2;
}
')
	second_cc :=
		os.exec(['cc', '-c', '-o', '${library_object}', library_source])
	assert second_cc.exit_code == 0, second_cc.output
	second_ar := os.exec(['ar', 'rcs', '${library}', '${library_object}'])
	assert second_ar.exit_code == 0, second_ar.output
	assert run_cached_module_cache_project(v3_bin, cache_dir, main_file) == '2'
}

fn test_cached_dev_dylib_invalidates_for_force_loaded_static_archive_change() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_cached_dev_force_loaded_archive_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	library_dir := os.join_path(root, 'archive')
	os.mkdir_all(library_dir) or { panic(err) }
	library_source := os.join_path(library_dir, 'value.c')
	library_object := os.join_path(library_dir, 'value.o')
	library := os.join_path(library_dir, 'libforcecached.a')
	write_module_cache_file(root, 'archive/value.c', 'int force_loaded_archive_value(void) {
	return 3;
}
')
	first_cc :=
		os.exec(['cc', '-c', '-o', '${library_object}', library_source])
	assert first_cc.exit_code == 0, first_cc.output
	first_ar := os.exec(['ar', 'rcs', '${library}', '${library_object}'])
	assert first_ar.exit_code == 0, first_ar.output
	write_module_cache_file(root, 'archive/archive.v', 'module archive

#flag -Wl,-force_load,@DIR/libforcecached.a

fn C.force_loaded_archive_value() int

pub fn value() int {
	return C.force_loaded_archive_value()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import archive

fn main() {
	println(archive.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	assert run_cached_module_cache_project(v3_bin, cache_dir, main_file) == '3'
	assert run_cached_module_cache_project(v3_bin, cache_dir, main_file) == '3'

	write_module_cache_file(root, 'archive/value.c', 'int force_loaded_archive_value(void) {
	return 4;
}
')
	second_cc :=
		os.exec(['cc', '-c', '-o', '${library_object}', library_source])
	assert second_cc.exit_code == 0, second_cc.output
	second_ar := os.exec(['ar', 'rcs', '${library}', '${library_object}'])
	assert second_ar.exit_code == 0, second_ar.output
	assert run_cached_module_cache_project(v3_bin, cache_dir, main_file) == '4'
}

fn test_standalone_build_preserves_split_weak_library_flag() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_cached_dev_weak_library_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'v.mod', "Module { name: 'cached_dev_weak_library' }\n")
	write_module_cache_file(root, 'optional.c', 'int cached_weak_library_value(void) {
	return 42;
}
')
	library := os.join_path(root, 'liboptional.dylib')
	build_library := os.exec(['cc', '-dynamiclib', '-o', '${library}',
		os.join_path(root, 'optional.c')])
	assert build_library.exit_code == 0, build_library.output
	write_module_cache_file(root, 'optional/optional.v', 'module optional

#flag -weak_library @VMODROOT/liboptional.dylib

fn C.cached_weak_library_value() int

pub fn value() int {
	return C.cached_weak_library_value()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import optional

fn main() {
	println(optional.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	output := os.join_path(root, 'output')
	compile_module_cache_project(v3_bin, cache_dir, main_file, output)
	assert run_module_cache_binary(output) == '42'
	inspection := os.exec(['otool', '-l', output])
	assert inspection.exit_code == 0, inspection.output
	assert inspection.output.contains('cmd LC_LOAD_WEAK_DYLIB'), inspection.output
	assert inspection.output.contains(library), inspection.output
	warm_output := os.join_path(root, 'warm')
	compile_module_cache_project(v3_bin, cache_dir, main_file, warm_output)
	assert run_module_cache_binary(warm_output) == '42'
}

fn test_incremental_cgen_preserves_interface_type_ids() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_interface_ids_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

interface Speaker {
	speak() string
}

struct Cat {}

fn (cat Cat) speak() string {
	_ = cat
	return "cat"
}

struct Dog {}

fn (dog Dog) speak() string {
	_ = dog
	return "dog"
}

fn dog_speaker() Speaker {
	return Dog{}
}

fn cached_dispatch() string {
	return dog_speaker().speak() + Cat{}.speak()
}

fn selected_speaker() Speaker {
	speaker := dog_speaker()
	return speaker
}

fn main() {
	println(cached_dispatch())
	println(selected_speaker().speak())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == 'dogcat\ndog'

	write_module_cache_file(root, 'main.v', 'module main

interface Speaker {
	speak() string
}

struct Cat {}

fn (cat Cat) speak() string {
	_ = cat
	return "cat"
}

struct Dog {}

fn (dog Dog) speak() string {
	_ = dog
	return "dog"
}

fn dog_speaker() Speaker {
	return Dog{}
}

fn cached_dispatch() string {
	return dog_speaker().speak() + Cat{}.speak()
}

fn selected_speaker() Speaker {
	return dog_speaker()
}

fn main() {
	println(cached_dispatch())
	println(selected_speaker().speak())
}
')
	baseline_output := os.join_path(root, 'baseline')
	compile_module_cache_project(v3_bin, cache_dir, main_file, baseline_output)
	assert run_module_cache_binary(baseline_output) == 'dogcat\ndog'

	write_module_cache_file(root, 'main.v', 'module main

interface Speaker {
	speak() string
}

struct Cat {}

fn (cat Cat) speak() string {
	_ = cat
	return "cat"
}

struct Dog {}

fn (dog Dog) speak() string {
	_ = dog
	return "dog"
}

fn dog_speaker() Speaker {
	return Dog{}
}

fn cached_dispatch() string {
	return dog_speaker().speak() + Cat{}.speak()
}

fn selected_speaker() Speaker {
	return Cat{}
}

fn main() {
	println(cached_dispatch())
	println(selected_speaker().speak())
}
')
	incremental_output := os.join_path(root, 'incremental')
	incremental :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', incremental_output, main_file])
	assert incremental.exit_code == 0, incremental.output
	assert incremental.output.contains('cgen (incremental)'), incremental.output
	assert run_module_cache_binary(incremental_output) == 'dogcat\ncat'
}

fn test_incremental_program_cache_preserves_import_order() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_import_order_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'initfirst/initfirst.v', 'module initfirst

fn init() {
	println("first")
}

pub fn marker() {}
')
	write_module_cache_file(root, 'initsecond/initsecond.v', 'module initsecond

fn init() {
	println("second")
}

pub fn marker() {}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import initfirst
import initsecond

fn main() {
	initfirst.marker()
	initsecond.marker()
	println("cold")
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == 'first\nsecond\ncold'

	write_module_cache_file(root, 'main.v', 'module main

import initfirst
import initsecond

fn main() {
	initfirst.marker()
	initsecond.marker()
	println("done")
}
')
	baseline_output := os.join_path(root, 'baseline')
	compile_module_cache_project(v3_bin, cache_dir, main_file, baseline_output)
	assert run_module_cache_binary(baseline_output) == 'first\nsecond\ndone'

	write_module_cache_file(root, 'main.v', 'module main

import initsecond
import initfirst

fn main() {
	initfirst.marker()
	initsecond.marker()
	println("done")
}
')
	reordered_output := os.join_path(root, 'reordered')
	reordered :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', reordered_output, main_file])
	assert reordered.exit_code == 0, reordered.output
	assert run_module_cache_binary(reordered_output) == 'second\nfirst\ndone'
}

fn test_incremental_program_cache_preserves_directive_order() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_incremental_directive_order_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

#define V3_INCREMENTAL_ORDER_VALUE 1
#undef V3_INCREMENTAL_ORDER_VALUE
#define V3_INCREMENTAL_ORDER_VALUE 2

fn incremental_directive_value() int {
	return C.V3_INCREMENTAL_ORDER_VALUE
}

fn main() {
	println(incremental_directive_value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '2'

	write_module_cache_file(root, 'main.v', 'module main

#define V3_INCREMENTAL_ORDER_VALUE 1
#undef V3_INCREMENTAL_ORDER_VALUE
#define V3_INCREMENTAL_ORDER_VALUE 2

fn incremental_directive_value() int {
	return C.V3_INCREMENTAL_ORDER_VALUE
}

fn main() {
	println(incremental_directive_value() + 0)
}
')
	baseline_output := os.join_path(root, 'baseline')
	compile_module_cache_project(v3_bin, cache_dir, main_file, baseline_output)
	assert run_module_cache_binary(baseline_output) == '2'

	write_module_cache_file(root, 'main.v', 'module main

#define V3_INCREMENTAL_ORDER_VALUE 2
#undef V3_INCREMENTAL_ORDER_VALUE
#define V3_INCREMENTAL_ORDER_VALUE 1

fn incremental_directive_value() int {
	return C.V3_INCREMENTAL_ORDER_VALUE
}

fn main() {
	println(incremental_directive_value() + 0)
}
')
	reordered_output := os.join_path(root, 'reordered')
	reordered :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', reordered_output, main_file])
	assert reordered.exit_code == 0, reordered.output
	assert run_module_cache_binary(reordered_output) == '1'
}
