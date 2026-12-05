module fastc

import os
import time
import v.cmdexec
import v.pref

const fastc_optimized_runtime_root = os.join_path(os.vtmp_dir(),
	'fastc_optimized_runtime_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fastc_optimized_runtime_root) or {}
}

fn fastc_optimized_runtime_program() !string {
	root := fastc_optimized_runtime_root
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	fixtures := {
		'grouped_propagation':            $embed_file('testdata/optimized_runtime/grouped_propagation.vv').to_string()
		'unsafe_for_assignment':          $embed_file('testdata/optimized_runtime/unsafe_for_assignment.vv').to_string()
		'contextual_empty_map':           $embed_file('testdata/optimized_runtime/contextual_empty_map.vv').to_string()
		'plain_local_member':             $embed_file('testdata/optimized_runtime/plain_local_member.vv').to_string()
		'nested_fixed_array_initializer': $embed_file('testdata/optimized_runtime/nested_fixed_array_initializer.vv').to_string()
		'atomic_aggregate':               $embed_file('testdata/optimized_runtime/atomic_aggregate.vv').to_string()
		'atomic_member_expression':       $embed_file('testdata/optimized_runtime/atomic_member_expression.vv').to_string()
		'argument_fallback':              $embed_file('testdata/optimized_runtime/argument_fallback.vv').to_string()
		'primitive_comparison':           $embed_file('testdata/optimized_runtime/primitive_comparison.vv').to_string()
		'aggregate_call_argument':        $embed_file('testdata/optimized_runtime/aggregate_call_argument.vv').to_string()
		'grouped_cast_expression':        $embed_file('testdata/optimized_runtime/grouped_cast_expression.vv').to_string()
	}
	mut imports := []string{cap: fixtures.len}
	mut cases := []string{cap: fixtures.len}
	for name, fixture in fixtures {
		probe := 'probe_${name}'
		dir := os.join_path(root, probe)
		os.mkdir_all(dir)!
		// Separate modules keep each probe's original type and function names independent.
		source := fixture.replace_once('module main\n', 'module ${probe}\n').replace_once('\nfn main() {',
			'\npub fn exercise() {')
		os.write_file(os.join_path(dir, 'probe.v'), source)!
		imports << 'import ${probe}'
		cases << '		"${name}" { ${probe}.exercise() }'
	}
	source := 'module main
${imports.join('\n')}

fn C.getenv(&char) &char

fn main() {
	selected := unsafe { C.getenv(c"FASTC_OPTIMIZED_RUNTIME_CASE") }
	if selected == unsafe { nil } { panic("missing FastC runtime case") }
	match unsafe { cstring_to_vstring(selected) } {
${cases.join('\n')}
		else { panic("unknown FastC runtime case") }
	}
}
'
	os.write_file(os.join_path(root, 'main.v'), source)!
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.building_v = true
	prefs.backend = 'fastc'
	prefs.ccompiler = 'clang'
	prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend']
	c_path := os.join_path(root, 'main.c')
	os.write_file(c_path, generate_files([root], prefs)!)!
	build := cmdexec.run('cc', ['-std=gnu11', '-pthread', '-O2', '-o', program, c_path])
	assert build.exit_code == 0, build.output
	return program
}

fn run_fastc_optimized_runtime_case(name string) {
	$if macos || linux {
		program := fastc_optimized_runtime_program() or { panic(err) }
		// A fresh process keeps each case's initialization and runtime state isolated.
		run := cmdexec.run_in_merged_with_env(program, [], '', {
			'FASTC_OPTIMIZED_RUNTIME_CASE': name
		})
		assert run.exit_code == 0, '${name}: ${run.output}'
	}
}

fn test_fastc_grouped_option_and_result_propagation_preserves_evaluation() {
	run_fastc_optimized_runtime_case('grouped_propagation')
}

fn test_fastc_unsafe_for_assignment_uses_existing_pointer_binding() {
	run_fastc_optimized_runtime_case('unsafe_for_assignment')
}

fn test_fastc_contextual_empty_maps_preserve_key_and_value_storage() {
	run_fastc_optimized_runtime_case('contextual_empty_map')
}

fn test_fastc_plain_local_direct_members_keep_runtime_field_values() {
	run_fastc_optimized_runtime_case('plain_local_member')
}

fn test_fastc_nested_fixed_array_initializer_preserves_function_scope() {
	run_fastc_optimized_runtime_case('nested_fixed_array_initializer')
}

fn test_fastc_atomic_aggregate_returns_declarations_and_destination_coercions() {
	run_fastc_optimized_runtime_case('atomic_aggregate')
}

fn test_fastc_atomic_direct_member_returns_and_destination_coercions_execute() {
	run_fastc_optimized_runtime_case('atomic_member_expression')
}

fn test_fastc_argument_fallback_member_and_scalar_values_execute() {
	run_fastc_optimized_runtime_case('argument_fallback')
}

fn test_fastc_plain_primitive_comparisons_runtime_keep_unsigned_and_boolean_values() {
	run_fastc_optimized_runtime_case('primitive_comparison')
}

fn test_fastc_aggregate_call_arguments_preserve_values_from_field_storage() {
	run_fastc_optimized_runtime_case('aggregate_call_argument')
}

fn test_fastc_grouped_arithmetic_and_embedded_casts_preserve_evaluation() {
	run_fastc_optimized_runtime_case('grouped_cast_expression')
}
