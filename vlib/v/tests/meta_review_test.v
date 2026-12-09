import os
import v.cmdexec
import v.tempname

// `v -meta` delegates to a helper compiler that the launcher builds with its own mode. CI
// runs a `-prod` V, so the first `-meta` call builds an optimized cmd/v, which takes longer
// than the test timeout. Build the same helper once, unoptimized, and call it directly.
// The launcher itself is covered by cmd/v/tests/meta_compiler_test.v.
const meta_compiler_dir = os.join_path(os.vtmp_dir(), 'meta_review_compiler_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(meta_compiler_dir) or {}
}

fn meta_compiler() string {
	compiler := os.join_path(meta_compiler_dir, 'vmeta' + $if windows { '.exe' } $else { '' })
	if os.exists(compiler) {
		return compiler
	}
	os.mkdir_all(meta_compiler_dir) or { panic(err) }
	// Like the launcher, build the helper without the VFLAGS of the programs it compiles.
	build, timed_out := cmdexec.run_merged_timed_with_env(@VEXE, ['-d', 'vmeta', '-gc', 'none',
		'-prealloc', '-o', compiler, os.join_path(@VEXEROOT, 'cmd', 'v')], 240_000, {
		'VFLAGS': ''
	}, false)
	assert !timed_out, build.output
	assert build.exit_code == 0, build.output
	return compiler
}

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
	return cmdexec.run_with_timeout(meta_compiler(), args, 180_000)
}

fn meta_review_assert_run(fixture MetaReviewFixture, expected string) {
	build := meta_review_build(fixture, false)
	assert build.exit_code == 0, build.output
	run := cmdexec.run_with_timeout(fixture.output, [], 30_000)
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == expected, run.output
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

fn meta_review_expect_batched_failures(batch string, preamble string, probes map[string]string, diagnostics map[string]string) ! {
	root := os.join_path(os.vtmp_dir(), 'meta_review_${batch}_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	meta_review_write_batch(root, preamble, probes)!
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

fn test_meta_rejects_implicit_array_and_select_runtime_bindings() ! {
	mut probes := map[string]string{}
	mut diagnostics := map[string]string{}
	for name in ['any_runtime', 'all_runtime', 'count_runtime', 'select_runtime'] {
		source := os.read_file(os.join_path(@DIR, 'testdata', 'meta_review', '${name}.vv'))!
		// The dispatcher owns the shared array constant. Keep the fixture's line numbers.
		probes[name] = source.replace_once('const it = 100', '')
		diagnostics[meta_review_error_position(source, '${name}.v')] = 'runtime binding'
	}
	meta_review_expect_batched_failures('bindings', 'const it = 100', probes, diagnostics)!
}

fn test_meta_compile_time_values_match_runtime() ! {
	fixture := new_meta_review_fixture('struct_values')!
	defer { os.rmdir_all(fixture.root) or {} }
	mut probes := {
		'struct_values': os.read_file(fixture.source)!
	}
	for name in ['struct_alias', 'struct_generic', 'custom_error', 'wrapper_identity', 'unsigned',
		'integer_intermediates', 'literal_promotion', 'bindings_static', 'layout_supported', 'branches',
		'enum_groups'] {
		probes[name] = os.read_file(os.join_path(@DIR, 'testdata', 'meta_review', '${name}.vv'))!
	}
	meta_review_write_batch(fixture.root, '', probes)!
	expected := 'imported meta structs ok\naliased meta structs ok\ngeneric meta structs ok\n' +
		'custom meta errors ok\nmeta wrapper identity ok\nunsigned meta values ok\n' +
		'intermediate meta integers ok\nmeta literal promotion ok\nstatic meta bindings ok\n' +
		'supported meta layout ok\nlexical meta branches ok\nenum meta groups ok'
	meta_review_assert_run(MetaReviewFixture{fixture.root, fixture.root, fixture.output}, expected)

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

fn test_meta_rejects_empty_layouts_and_error_alias_conversions() ! {
	mut probes := map[string]string{}
	mut diagnostics := map[string]string{}
	// Use equal-width constant names to keep the diagnostic columns.
	for name, size_constant in {
		'empty_layout':        'size_of_struct'
		'nested_empty_layout': 'size_of_nested'
		'array_empty_layout':  'size_for_array'
	} {
		source := os.read_file(os.join_path(@DIR, 'testdata', 'meta_review', '${name}.vv'))!
		probes[name] = source.replace_once('struct Empty {}', '').replace('evaluated_size', size_constant)
		diagnostics[meta_review_error_position(source, '${name}.v')] = 'empty aggregate layout depends on the target c compiler'
	}
	alias_source := os.read_file(os.join_path(@DIR, 'testdata', 'meta_review', 'error_alias.vv'))!
	probes['error_alias'] = alias_source
	diagnostics[meta_review_error_position(alias_source, 'error_alias.v')] = 'error alias'
	meta_review_expect_batched_failures('layout', 'struct Empty {}', probes, diagnostics)!
}
