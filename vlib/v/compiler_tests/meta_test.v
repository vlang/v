import os
import v.cmdexec
import v.tempname

struct MetaFixture {
	root   string
	source string
	output string
}

fn new_meta_fixture(name string) !MetaFixture {
	root := os.join_path(os.vtmp_dir(), 'meta_${name}_${tempname.unique_token()}')
	os.mkdir_all(root)!
	source := os.join_path(root, 'main.v')
	os.cp(os.join_path(@DIR, 'testdata', 'meta', '${name}.vv'), source)!
	return MetaFixture{
		root:   root
		source: source
		output: os.join_path(root, 'program')
	}
}

fn new_meta_import_fixture(name string) !MetaFixture {
	root := os.join_path(os.vtmp_dir(), 'meta_import_${name}_${tempname.unique_token()}')
	os.mkdir_all(os.join_path(root, 'helper'))!
	source := os.join_path(root, 'main.v')
	os.cp(os.join_path(@DIR, 'testdata', 'meta', 'imports', '${name}.vv'), source)!
	os.cp(os.join_path(@DIR, 'testdata', 'meta', 'imports', 'helper.vv'),
		os.join_path(root, 'helper', 'helper.v'))!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'meta_fixture' }")!
	return MetaFixture{
		root:   root
		source: source
		output: os.join_path(root, 'program')
	}
}

fn meta_build(fixture MetaFixture, flags []string, c_only bool) os.Result {
	output := if c_only { fixture.output + '.c' } else { fixture.output }
	mut args := flags.clone()
	args << ['-b', 'c', '-o', output, fixture.source]
	return cmdexec.run_with_timeout(@VEXE, args, 180_000)
}

fn meta_run(fixture MetaFixture, expected string, args ...string) {
	result := cmdexec.run_with_timeout(fixture.output, args, 30_000)
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == expected, result.output
}

const meta_runtime_root = os.join_path(os.vtmp_dir(), 'meta_runtime_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(meta_runtime_root) or {}
}

// These standalone fixtures have distinct declarations and the same build flags.
// Build on first use and run each entry point in its own process.
fn meta_run_shared(name string, expected string) ! {
	fixture := MetaFixture{
		root:   meta_runtime_root
		source: meta_runtime_root
		output: os.join_path(meta_runtime_root, 'program' + $if windows { '.exe' } $else { '' })
	}
	if !os.is_file(fixture.output) {
		os.mkdir_all(fixture.root)!
		mut cases := []string{}
		for id in ['numeric', 'bounds', 'generics', 'short_circuit', 'lexical_scope'] {
			source := os.read_file(os.join_path(@DIR, 'testdata', 'meta', '${id}.vv'))!
			os.write_file(os.join_path(fixture.root, '${id}.v'), source.replace_once('fn main()', 'fn run_${id}()'))!
			cases << "\t\t'${id}' { run_${id}() }"
		}
		os.write_file(os.join_path(fixture.root, 'main.v'), "module main

import os

fn main() {
	match os.args[1] {
${cases.join('\n')}
		else { panic('unknown meta fixture') }
	}
}
")!
		result := meta_build(fixture, ['-nocache'], false)
		assert result.exit_code == 0, result.output
	}
	meta_run(fixture, expected, name)
}

fn meta_c_contains_function(source string, name string) bool {
	for line in source.split_into_lines() {
		// Assertion messages retain the original V spelling, including a
		// $comptime call. Inspect C code rather than those diagnostic strings.
		if line.contains('"') || line.trim_space().starts_with('//') {
			continue
		}
		if line.contains('${name}(') {
			return true
		}
	}
	return false
}

fn meta_error_position(path string) string {
	source := os.read_file(path) or { panic(err) }
	for i, line in source.split_into_lines() {
		if line.contains('// meta-error') {
			return '${os.file_name(path)}:${i + 1}:'
		}
	}
	panic('fixture has no expected error position: ${path}')
}

fn meta_check_errors(fixture MetaFixture, expected map[string]string, flags []string) {
	defer { os.rmdir_all(fixture.root) or {} }
	result := meta_build(fixture, ['-nocache', ...flags], true)
	assert result.exit_code != 0, '${expected.keys()} unexpectedly compiled'
	assert !result.output.contains('timed out'), result.output
	lines := result.output.split_into_lines()
	for path, message in expected {
		position := meta_error_position(path)
		assert lines.any(it.contains(position) && it.contains('error:')
			&& it.all_after('error:').to_lower().contains(message)), 'expected ${message} at ${position}\n${result.output}'
	}
}

fn meta_expect_failure(fixture MetaFixture, message string, flags ...string) {
	meta_check_errors(fixture, {
		fixture.source: message
	}, flags)
}

// Only group errors reported in the same compiler phase. Separate modules
// keep declarations local and distinct filenames identify each diagnostic.
fn meta_expect_failure_batch(cases map[string]string, flags ...string) ! {
	root := os.join_path(os.vtmp_dir(), 'meta_errors_${tempname.unique_token()}')
	mut expected := map[string]string{}
	mut imports := []string{}
	mut calls := []string{}
	for name, message in cases {
		mod_name := 'fixture_${name}'
		os.mkdir_all(os.join_path(root, mod_name))!
		source := os.read_file(os.join_path(@DIR, 'testdata', 'meta', '${name}.vv'))!
		path := os.join_path(root, mod_name, '${name}.v')
		expected[path] = message
		os.write_file(path, source.replace_once('module main',
			'module ${mod_name}').replace_once('fn main()', 'pub fn exercise()'))!
		imports << 'import ${mod_name}'
		calls << '\t${mod_name}.exercise()'
	}
	fixture := MetaFixture{
		root:   root
		source: os.join_path(root, 'main.v')
		output: os.join_path(root, 'program')
	}
	os.write_file(fixture.source, 'module main\n\n${imports.join('\n')}\n\nfn main() {\n${calls.join('\n')}\n}\n')!
	meta_check_errors(fixture, expected, flags)
}

fn test_meta_executes_functions_and_materializes_composite_values() {
	fixture := new_meta_fixture('values')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	result := meta_build(fixture, ['-nocache'], false)
	assert result.exit_code == 0, result.output
	assert !result.output.contains('unused function:'), result.output
	meta_run(fixture, 'meta values ok')
	c_source := os.read_file(fixture.output + '.c')!
	for name in ['meta_fibonacci', 'meta_selected_squares', 'meta_record', 'meta_attributed_total',
		'meta_attributed_method', 'meta_crc_table'] {
		// No definition or call to the generator survives dead-code elimination.
		// A runtime initializer would need both, even if the executable happened to
		// produce the same answers as the evaluator.
		assert !meta_c_contains_function(c_source, name), 'compile-time generator remains in C: ${name}'
	}
}

fn test_meta_integer_and_float_semantics_match_runtime() {
	meta_run_shared('numeric', 'meta numeric ok')!
}

fn test_meta_results_are_available_to_array_and_enum_declarations() {
	meta_run_shared('bounds', 'meta bounds ok')!
}

fn test_meta_executes_generic_functions() {
	meta_run_shared('generics', 'meta generics ok')!
}

fn test_meta_preserves_runtime_library_generic_specializations() {
	fixture := new_meta_fixture('library_generics')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	result := meta_build(fixture, ['-nocache'], false)
	assert result.exit_code == 0, result.output
	meta_run(fixture, 'library generics ok')
}

fn test_meta_methods_closures_and_handled_optional_results() {
	fixture := new_meta_fixture('functions')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	result := meta_build(fixture, ['-nocache'], false)
	assert result.exit_code == 0, result.output
	meta_run(fixture, 'meta functions ok')
	c_source := os.read_file(fixture.output + '.c')!
	assert !meta_c_contains_function(c_source, 'meta_validate'), 'compile-time validator remains in C'
}

fn test_meta_does_not_execute_program_initialization() {
	fixture := new_meta_fixture('startup')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	result := meta_build(fixture, ['-nocache'], false)
	assert result.exit_code == 0, result.output
	assert !result.output.contains('runtime init'), result.output
	assert !result.output.contains('runtime main'), result.output
	meta_run(fixture, 'runtime init\nruntime main')
}

fn test_meta_constant_selection_preserves_short_circuit_evaluation() {
	meta_run_shared('short_circuit', 'meta short circuit ok')!
}

fn test_meta_evaluates_comptime_attributes_by_default() {
	fixture := new_meta_fixture('normal')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	plain := meta_build(fixture, ['-nocache'], true)
	assert plain.exit_code == 0, plain.output
	plain_c := os.read_file(fixture.output + '.c')!
	assert !meta_c_contains_function(plain_c, 'meta_ordinary'), 'compile-time generator remains in C'

	explicit := new_meta_fixture('startup')!
	defer {
		os.rmdir_all(explicit.root) or {}
	}
	result := meta_build(explicit, ['-nocache'], true)
	assert result.exit_code == 0, result.output
}

fn test_meta_import_resolution_and_changed_dependency() {
	fixture := new_meta_import_fixture('main')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	// Leave the normal module cache enabled: meta evaluation must always see
	// source bodies, including an imported helper changed between compilations.
	first := meta_build(fixture, [], false)
	assert first.exit_code == 0, first.output
	meta_run(fixture, 'meta imports ok')
	helper := os.join_path(fixture.root, 'helper', 'helper.v')
	helper_source := os.read_file(helper)!
	os.write_file(helper, helper_source.replace('return n * n', 'return n * n + 1'))!
	main_source := os.read_file(fixture.source)!
	os.write_file(fixture.source, main_source.replace('imported_value == 91', 'imported_value == 97')
		.replace('annotated_value == 14', 'annotated_value == 17'))!
	second := meta_build(fixture, [], false)
	assert second.exit_code == 0, second.output
	meta_run(fixture, 'meta imports ok')
}

fn test_meta_rejects_runtime_inputs_and_host_effects() {
	meta_expect_failure_batch({
		'runtime_input':        'value'
		'runtime_shadow':       'value'
		'runtime_local_shadow': 'value'
		'runtime_loop_input':   'value'
	})!
	meta_expect_failure(new_meta_fixture('global_input')!, 'global', '-enable-globals')
	meta_expect_failure(new_meta_fixture('host_effect')!, 'os.')
}

fn test_meta_constant_lookup_respects_lexical_scope() {
	meta_run_shared('lexical_scope', 'meta lexical scope ok')!
}

fn test_meta_evaluation_failures_are_source_diagnostics() {
	meta_expect_failure_batch({
		'panic':         'meta panic sentinel'
		'division_zero': 'zero'
		'out_of_bounds': 'bounds'
	})!
}

fn test_meta_stops_unbounded_computation() {
	meta_expect_failure_batch({
		'infinite_loop':      'exceeded'
		'infinite_recursion': 'exceeded'
	}, '-meta-limit', '2000')!
}

fn test_meta_does_not_bypass_type_or_visibility_checks() {
	meta_expect_failure_batch({
		'wrong_argument': 'string'
		'invalid_branch': 'string'
	})!
	meta_expect_failure(new_meta_fixture('invalid_generic')!, 'string')
	meta_expect_failure(new_meta_import_fixture('private')!, 'is private')
}

fn test_meta_layout_queries_use_the_compilation_target() {
	fixture := new_meta_fixture('target')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	for arch, width in {
		'x86':   '4'
		'arm64': '8'
	} {
		result := meta_build(fixture, ['-nocache', '-os', 'linux', '-arch', arch, '-d',
			'meta_pointer_bytes=${width}'], true)
		assert result.exit_code == 0, '${arch}: ${result.output}'
		c_source := os.read_file(fixture.output + '.c')!
		assert !meta_c_contains_function(c_source, 'meta_pointer_size'), arch
	}
}
