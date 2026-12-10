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

fn meta_run(fixture MetaFixture, expected string) {
	result := cmdexec.run_with_timeout(fixture.output, [], 30_000)
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == expected, result.output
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

fn meta_assert_error_position(fixture MetaFixture, output string) {
	source := os.read_file(fixture.source) or { panic(err) }
	for i, line in source.split_into_lines() {
		if line.contains('// meta-error') {
			assert output.contains('main.v:${i + 1}:'), output
			return
		}
	}
	assert false, 'fixture has no expected error position: ${fixture.source}'
}

fn meta_expect_failure(name string, flags []string, message string) {
	fixture := new_meta_fixture(name) or { panic(err) }
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	mut args := ['-nocache']
	args << flags
	result := meta_build(fixture, args, true)
	assert result.exit_code != 0, '${name} unexpectedly compiled'
	assert result.output.to_lower().contains(message), result.output
	assert !result.output.contains('timed out'), result.output
	meta_assert_error_position(fixture, result.output)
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
	fixture := new_meta_fixture('numeric')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	result := meta_build(fixture, ['-nocache'], false)
	assert result.exit_code == 0, result.output
	meta_run(fixture, 'meta numeric ok')
}

fn test_meta_results_are_available_to_array_and_enum_declarations() {
	fixture := new_meta_fixture('bounds')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	result := meta_build(fixture, ['-nocache'], false)
	assert result.exit_code == 0, result.output
	meta_run(fixture, 'meta bounds ok')
}

fn test_meta_executes_generic_functions() {
	fixture := new_meta_fixture('generics')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	result := meta_build(fixture, ['-nocache'], false)
	assert result.exit_code == 0, result.output
	meta_run(fixture, 'meta generics ok')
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
	fixture := new_meta_fixture('short_circuit')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	result := meta_build(fixture, ['-nocache'], false)
	assert result.exit_code == 0, result.output
	meta_run(fixture, 'meta short circuit ok')
}

fn test_meta_evaluates_attributed_constants_and_preserves_runtime_calls() {
	fixture := new_meta_fixture('normal')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	plain := meta_build(fixture, ['-nocache'], true)
	assert plain.exit_code == 0, plain.output
	plain_c := os.read_file(fixture.output + '.c')!
	assert !meta_c_contains_function(plain_c, 'meta_ordinary'), 'attributed constant retained its runtime call'
	assert meta_c_contains_function(plain_c, 'runtime_ordinary'), 'unmarked constant lost its runtime call'
	assert meta_c_contains_function(plain_c, 'meta_runtime'), 'attributed runtime call was evaluated at compile time'
}

fn test_meta_evaluates_imported_attributes_without_explicit_markers() {
	fixture := new_meta_import_fixture('attributed')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	result := meta_build(fixture, [], false)
	assert result.exit_code == 0, result.output
	meta_run(fixture, 'meta imported attribute ok')
	c_source := os.read_file(fixture.output + '.c')!
	assert !meta_c_contains_function(c_source, 'annotated'), 'imported compile-time call remains in C'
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
	meta_expect_failure('runtime_input', [], 'value')
	meta_expect_failure('runtime_shadow', [], 'value')
	meta_expect_failure('runtime_local_shadow', [], 'value')
	meta_expect_failure('runtime_loop_input', [], 'value')
	meta_expect_failure('global_input', ['-enable-globals'], 'global')
	meta_expect_failure('host_effect', [], 'os.')
}

fn test_meta_constant_lookup_respects_lexical_scope() {
	fixture := new_meta_fixture('lexical_scope')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	result := meta_build(fixture, ['-nocache'], false)
	assert result.exit_code == 0, result.output
	meta_run(fixture, 'meta lexical scope ok')
}

fn test_meta_evaluation_failures_are_source_diagnostics() {
	meta_expect_failure('panic', [], 'meta panic sentinel')
	meta_expect_failure('division_zero', [], 'zero')
	meta_expect_failure('out_of_bounds', [], 'bounds')
}

fn test_meta_stops_unbounded_computation() {
	meta_expect_failure('infinite_loop', ['-meta-limit', '2000'], 'exceeded')
	meta_expect_failure('infinite_recursion', ['-meta-limit', '2000'], 'exceeded')
}

fn test_meta_does_not_bypass_type_or_visibility_checks() {
	meta_expect_failure('wrong_argument', [], 'string')
	meta_expect_failure('invalid_branch', [], 'string')
	meta_expect_failure('invalid_generic', [], 'string')
	fixture := new_meta_import_fixture('private')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	result := meta_build(fixture, ['-nocache'], true)
	assert result.exit_code != 0, result.output
	assert result.output.contains('private'), result.output
	meta_assert_error_position(fixture, result.output)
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
