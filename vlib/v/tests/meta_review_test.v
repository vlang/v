import os
import v.cmdexec
import v.tempname

struct MetaReviewFixture {
	root   string
	source string
	output string
}

fn new_meta_review_fixture(name string) !MetaReviewFixture {
	root := os.join_path(os.vtmp_dir(), 'meta_review_${name}_${tempname.unique_token()}')
	os.mkdir_all(root)!
	source := os.join_path(root, 'main.v')
	os.cp(os.join_path(@DIR, 'testdata', 'meta_review', '${name}.vv'), source)!
	if name.starts_with('struct_') {
		os.mkdir_all(os.join_path(root, 'sample'))!
		os.cp(os.join_path(@DIR, 'testdata', 'meta_review', 'sample.vv'),
			os.join_path(root, 'sample', 'sample.v'))!
		os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'meta_review_fixture' }")!
	}
	return MetaReviewFixture{
		root:   root
		source: source
		output: os.join_path(root, 'program')
	}
}

fn meta_review_build(fixture MetaReviewFixture, c_only bool) os.Result {
	output := if c_only { fixture.output + '.c' } else { fixture.output }
	mut args := ['-meta', '-nocache', '-b', 'c']
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			args << '-glibc'
		}
	}
	args << ['-o', output, fixture.source]
	return cmdexec.run_with_timeout(@VEXE, args, 180_000)
}

fn meta_review_expect_run(name string, expected string) {
	fixture := new_meta_review_fixture(name) or { panic(err) }
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	meta_review_assert_run(fixture, expected)
}

fn meta_review_assert_run(fixture MetaReviewFixture, expected string) {
	build := meta_review_build(fixture, false)
	assert build.exit_code == 0, build.output
	run := cmdexec.run_with_timeout(fixture.output, [], 30_000)
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == expected, run.output
}

fn meta_review_expect_failure(name string, message string) {
	fixture := new_meta_review_fixture(name) or { panic(err) }
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	result := meta_review_build(fixture, true)
	assert result.exit_code != 0, '${name} unexpectedly compiled'
	assert result.output.to_lower().contains(message), result.output
	assert !result.output.contains('timed out'), result.output
	source := os.read_file(fixture.source) or { panic(err) }
	assert result.output.contains(meta_review_error_position(source, 'main.v')), result.output
}

fn meta_review_error_position(source string, filename string) string {
	for i, line in source.split_into_lines() {
		if line.contains('// meta-error') {
			return '${filename}:${i + 1}:'
		}
	}
	panic('fixture has no expected error position: ${filename}')
}

fn meta_review_write_batch(root string, preamble string, probes map[string]string) ! {
	mut calls := []string{}
	for name, source in probes {
		filename := '${name}.v'
		entry := 'check_${name}'
		os.write_file(os.join_path(root, filename), source.replace_once('fn main()', 'fn ${entry}()'))!
		calls << '\t${entry}()'
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main\n\n${preamble}\n\nfn main() {\n${calls.join('\n')}\n}\n')!
}

fn meta_review_expect_batched_failures(batch string, preamble string, probes map[string]string, message string) ! {
	root := os.join_path(os.vtmp_dir(), 'meta_review_${batch}_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	meta_review_write_batch(root, preamble, probes)!
	mut diagnostics := map[string]string{}
	for name, source in probes {
		diagnostics[meta_review_error_position(source, '${name}.v')] = message
	}
	meta_review_assert_batched_failures(MetaReviewFixture{root, root, os.join_path(root, 'program')},
		diagnostics)
}

fn meta_review_assert_batched_failures(fixture MetaReviewFixture, diagnostics map[string]string) {
	result := meta_review_build(fixture, true)
	assert result.exit_code != 0, result.output
	assert !result.output.contains('timed out'), result.output
	lines := result.output.split_into_lines()
	for position, message in diagnostics {
		assert lines.any(it.contains(position) && it.contains(': error: ')
			&& it.to_lower().contains(message)), result.output
	}
}

fn meta_review_expect_batched_runs(batch string, names []string, expected string) ! {
	root := os.join_path(os.vtmp_dir(), 'meta_review_${batch}_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut probes := map[string]string{}
	for name in names {
		probes[name] = os.read_file(os.join_path(@DIR, 'testdata', 'meta_review', '${name}.vv'))!
	}
	meta_review_write_batch(root, '', probes)!
	meta_review_assert_run(MetaReviewFixture{root, root, os.join_path(root, 'program')}, expected)
}

fn test_meta_integer_folding_matches_runtime() ! {
	meta_review_expect_batched_runs('integer_arithmetic', ['unsigned', 'integer_intermediates',
		'literal_promotion'], 'unsigned meta values ok\nintermediate meta integers ok\nmeta literal promotion ok')!
}

fn test_meta_custom_errors_follow_runtime_result_control_flow() {
	meta_review_expect_run('custom_error', 'custom meta errors ok')
}

fn test_meta_rejects_implicit_array_and_select_runtime_bindings() ! {
	mut probes := map[string]string{}
	for name in ['any_runtime', 'all_runtime', 'count_runtime', 'select_runtime'] {
		source := os.read_file(os.join_path(@DIR, 'testdata', 'meta_review', '${name}.vv'))!
		// The dispatcher owns the shared array constant. Keep the fixture's line numbers.
		probes[name] = source.replace_once('const it = 100', '')
	}
	meta_review_expect_batched_failures('bindings', 'const it = 100', probes, 'runtime binding')!
}

fn test_meta_implicit_binding_types_do_not_capture_custom_method_arguments() {
	meta_review_expect_run('bindings_static', 'static meta bindings ok')
}

fn test_meta_type_branches_use_lexical_types_and_preserve_enum_identity() ! {
	meta_review_expect_batched_runs('type_branches', ['branches', 'enum_groups'],
		'lexical meta branches ok\nenum meta groups ok')!
}

fn test_meta_imported_struct_results_keep_synthesized_provenance() ! {
	fixture := new_meta_review_fixture('struct_values')!
	defer { os.rmdir_all(fixture.root) or {} }
	probes := {
		'struct_values': os.read_file(fixture.source)!
		'struct_alias':  os.read_file(os.join_path(@DIR, 'testdata', 'meta_review', 'struct_alias.vv'))!
	}
	meta_review_write_batch(fixture.root, '', probes)!
	meta_review_assert_run(MetaReviewFixture{fixture.root, fixture.root, fixture.output},
		'imported meta structs ok\naliased meta structs ok')

	rejected := new_meta_review_fixture('struct_noinit_access')!
	defer { os.rmdir_all(rejected.root) or {} }
	private_source := os.read_file(os.join_path(@DIR, 'testdata', 'meta_review', 'struct_private_access.vv'))!
	noinit_source := os.read_file(rejected.source)!
	meta_review_write_batch(rejected.root, '', {
		'struct_private_access': private_source
		'struct_noinit_access':  noinit_source
	})!
	meta_review_assert_batched_failures(MetaReviewFixture{rejected.root, rejected.root, rejected.output},
		{
			meta_review_error_position(private_source, 'struct_private_access.v'): 'private field'
			meta_review_error_position(noinit_source, 'struct_noinit_access.v'):   '@[noinit]'
		})
}

fn test_meta_layout_rejects_empty_aggregates_instead_of_guessing() ! {
	meta_review_expect_run('layout_supported', 'supported meta layout ok')
	mut probes := map[string]string{}
	// Use equal-width constant names to keep the diagnostic columns.
	for name, size_constant in {
		'empty_layout':        'size_of_struct'
		'nested_empty_layout': 'size_of_nested'
		'array_empty_layout':  'size_for_array'
	} {
		source := os.read_file(os.join_path(@DIR, 'testdata', 'meta_review', '${name}.vv'))!
		probes[name] = source.replace_once('struct Empty {}', '').replace('evaluated_size', size_constant)
	}
	meta_review_expect_batched_failures('layout', 'struct Empty {}', probes,
		'empty aggregate layout depends on the target c compiler')!
}

fn test_meta_rejects_error_aliases_that_lose_identity_at_an_interface() {
	meta_review_expect_failure('error_alias', 'error alias')
}

fn test_meta_wrappers_do_not_collide_with_user_structs() {
	meta_review_expect_run('wrapper_identity', 'meta wrapper identity ok')
}

fn test_meta_materializes_concrete_generic_struct_fields() {
	meta_review_expect_run('struct_generic', 'generic meta structs ok')
}
