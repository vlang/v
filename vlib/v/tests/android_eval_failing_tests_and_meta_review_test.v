import os
import v.cmdexec
import v.eval
import v.tempname

fn test_android_print_keeps_its_prototype_with_system_headers() {
	root := os.join_path(os.vtmp_dir(), 'android_print_declaration_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	arches := ['arm64', 'arm32', 'amd64']
	for system_headers in [false, true] {
		prefix := if system_headers { '#include <stdlib.h>\nfn C.rand() i32\n' } else { '' }
		value := if system_headers { 'C.rand()' } else { '42' }
		os.write_file(source, 'module main\n${prefix}
fn main() {
	value := ${value}
	println("value: \${value}")
	eprintln("value: \${value}")
}
')!
		mut builds := []thread os.Result{}
		for arch in arches {
			output := os.join_path(root, '${arch}.c')
			builds << spawn cmdexec.run_in_merged_with_env(@VEXE,
				['-nocache', '-os', 'android', '-arch', arch, '-gc', 'none', '-o', output, source], '', {
					'VEXE':   @VEXE
					'VFLAGS': ''
				})
		}
		// Join all builds before rewriting the shared source for the next header mode.
		for i, generated in builds.wait() {
			arch := arches[i]
			assert generated.exit_code == 0, generated.output
			code := os.read_file(os.join_path(root, '${arch}.c'))!
			declarations := code.split_into_lines().filter(it.starts_with('i32 android_print('))
			assert declarations.len == 1, '${arch}, system_headers=${system_headers}: ${declarations}'
			declaration := declarations[0]
			assert declaration.contains('void*') && declaration.contains('const char*')
			assert declaration.ends_with('...);'), declaration
			declaration_pos := code.index(declaration) or { panic('missing declaration') }
			for stream in ['stdout', 'stderr'] {
				call_pos := code.index('android_print(${stream},') or {
					panic('missing ${stream} call')
				}
				assert declaration_pos < call_pos
			}
		}
	}
}

fn test_eval_implicit_void_result_returns_success() {
	mut e := eval.create()
	e.run_text('
fn success() ! {}
fn nested() ! { success()! }
fn explicit() ! { return }
fn failure() ! { return error("expected") }
fn main() {
	success() or { panic(err) }
	nested() or { panic(err) }
	explicit() or { panic(err) }
	callback := fn () ! { success()! }
	callback() or { panic(err) }
	mut failed := false
	failure() or { failed = true; assert err.msg() == "expected" }
	assert failed
}
') or { panic(err) }
}

fn failure_fixture_flags() []string {
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang' || asan_glibc {
			// Keep the inferred define order to share the module cache.
			return ['-glibc']
		}
	}
	return []string{}
}

fn deferred_file_flush_line(i int) string {
	return '第${i:03}: {"code":200,"msg":"数据请求成功","word":"possible","meaning":"可能的；合适的","url":"https://dict.example/api?word=possible"}'
}

fn deferred_file_flush_expected() string {
	line_sep := $if windows { '\r\n' } $else { '\n' }
	mut lines := []string{cap: 160}
	for i in 0 .. 160 {
		lines << deferred_file_flush_line(i)
	}
	return lines.join(line_sep) + line_sep
}

fn test_failures_report_diagnostics_and_run_deferred_cleanup() {
	workspace := os.join_path(os.vtmp_dir(), 'failure_diagnostics_${os.getpid()}')
	os.mkdir(workspace)!
	defer {
		os.rmdir_all(workspace) or {}
	}
	cleanup_path := os.join_path(workspace, 'v_assert_failed_defer_cleanup_test.txt')
	deferred_file_close_path := os.join_path(workspace, 'v_assert_failed_deferred_file_close_test.txt')
	hook_log := os.join_path(workspace, 'hooks.log')
	fixture := os.real_path(os.join_path(@VMODROOT, 'vlib/v/tests/testdata/failure_diagnostics_test.v'))
	mut flags := failure_fixture_flags()
	$if linux {
		job := os.getenv('GITHUB_JOB')
		if job in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] {
			// Use the shard's no-GC mode when testing diagnostics and deferred cleanup.
			flags << ['-gc', 'none']
		}
		if job == 'sanitize-memory-clang' {
			flags << ['-d', 'no_segfault_handler']
		}
	}
	// Run the full fixture so the diagnostics and hook order can be checked together.
	res := cmdexec.run_in_merged_with_env(@VEXE, [...flags, '-test-runner', 'normal', fixture], '', {
		'VCOLORS':                        'never'
		'VTMP':                           workspace
		'VTEST_ONLY_FN':                  ''
		'V_FAILURE_DIAGNOSTICS_DIR':      workspace
		'V_FAILURE_DIAGNOSTICS_HOOK_LOG': hook_log
	})
	assert res.exit_code == 1, res.output
	for diagnostic in [
		'21: fn test_assert_offsetof',
		'25: fn test_assert_sizeof',
		'60: fn test_example failed propagation with error: failing test with return, err: oh no',
		'66: fn test_example_2 failed propagation with error: oh no',
		'81: fn test_scoped_defer_cleanup_runs_on_assert_failure',
		'93: fn test_deferred_file_close_flushes_on_assert_failure',
	] {
		assert res.output.contains('failure_diagnostics_test.v:${diagnostic}'), res.output
	}
	for expression in [
		'assert __offsetof(Abc, y) == 1',
		'assert sizeof(Abc) == sizeof(Xyz)',
		"assert 'sizeof(AssertSourceType)' == 'sizeof(int)'",
		"assert '__offsetof(AssertSourceType, value)' == 'offsetof(AssertSourceType, value)'",
		'assert sizeof(&AssertSourceType) == 0',
		'assert sizeof([2]AssertSourceType) == 0',
	] {
		assert res.output.contains(expression), res.output
	}
	assert res.output.contains('assert false'), res.output
	assert !os.exists(cleanup_path)
	content := os.read_file(deferred_file_close_path)!
	assert content == deferred_file_flush_expected()

	hooks := os.read_lines(hook_log)!
	assert hooks.len > 0
	assert hooks.first() == 'testsuite_begin'
	assert hooks.last() == 'testsuite_end'
	assert hooks.filter(it == 'test_hook_order_one' || it == 'test_hook_order_two') == [
		'test_hook_order_one',
		'test_hook_order_two',
	]
	first := hooks.index('test_hook_order_one')
	assert first > 0 && first + 5 <= hooks.len
	assert hooks[first - 1..first + 5] == [
		'before_each',
		'test_hook_order_one',
		'after_each',
		'before_each',
		'test_hook_order_two',
		'after_each',
	]
}

fn lazy_assert_failure_source(entry string) string {
	return 'fn failure_message(mut calls []int) string {
	calls[0]++
	println("message calls: " + calls[0].str())
	return "message payload"
}

fn ${entry}() {
	mut calls := [0]
	assert false, "failure: \${failure_message(mut calls)}"
}
'
}

fn assert_lazy_message(output string) {
	assert output.split_into_lines().filter(it.starts_with('message calls: ')) == ['message calls: 1'], output
	assert output.contains('failure: message payload'), output
}

fn lazy_failure_fixture_flags() []string {
	mut flags := [...failure_fixture_flags(), '-nocache', '-gc', 'none', '-cc', @CCOMPILER]
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			// These probes fail by assertion and exercise the diagnostic output.
			flags << ['-d', 'no_segfault_handler']
		}
	}
	return flags
}

fn test_failing_assert_evaluates_and_prints_message_once() {
	source := os.join_path(os.vtmp_dir(), 'assert_lazy_failure_${os.getpid()}.v')
	defer {
		os.rm(source) or {}
	}
	os.write_file(source, lazy_assert_failure_source('main'))!
	result := os.exec([@VEXE, ...lazy_failure_fixture_flags(), 'run', source])
	assert result.exit_code != 0, result.output
	assert_lazy_message(result.output)
}

fn test_run_only_reports_filtered_failures() {
	test_path := os.join_path(os.vtmp_dir(), 'issue_22778_run_only_${os.getpid()}_test.v')
	defer {
		os.rm(test_path) or {}
	}
	test_source := 'fn test_ok() {
	println("unselected test ran")
	assert true
}

' + lazy_assert_failure_source('test_fail')
	os.write_file(test_path, test_source)!
	res := cmdexec.run_in_merged_with_env(@VEXE, [...lazy_failure_fixture_flags(), '-test-runner',
		'normal', '-run-only', 'test_fail', 'run', test_path], '', {
		'VCOLORS': 'never'
	})
	assert res.exit_code == 1, res.output
	assert res.output.contains('fn test_fail'), res.output
	assert !res.output.contains('fn test_ok'), res.output
	assert !res.output.contains('unselected test ran'), res.output
	assert_lazy_message(res.output)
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
	mut args := ['-nocache', '-b', 'c']
	if c_only {
		args << '-no-builtin'
	}
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			args << '-glibc'
		}
	}
	args << ['-o', output, fixture.source]
	return cmdexec.run_with_timeout(@VEXE, args, 180_000)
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
	// The alias probe needs the IError method set. The meta reference test also
	// checks the same fixture against builtin.IError.
	meta_review_expect_batched_failures('layout', 'struct Empty {}
interface IError {
	msg() string
	code() int
}', probes, diagnostics)!
}

fn test_json_builtin_named_fields_from_cached_import() ! {
	$if windows {
		return
	}
	os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'builtin_named_fields_cache_${os.getpid()}')
	modules := os.join_path(root, 'modules')
	module_dir := os.join_path(modules, 'namedfields')
	os.mkdir_all(module_dir)!
	cache := os.join_path(root, 'cache')
	defer { os.rmdir_all(root) or {} }
	// Select cache use explicitly; a parent test runner may pass -nocache in VFLAGS.
	environment := {
		'VFLAGS':                              ''
		'VOSARGS':                             ''
		'V3_CACHE_FORCE_SOURCE':               ''
		'V3_CACHE_TRACE':                      '1'
		'V3CACHE':                             cache
		'VTMP':                                cache
		'VMODULES':                            modules
		'V3_CACHE_DISABLE_INCREMENTAL':        '1'
		'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE': '1'
	}
	os.write_file(os.join_path(module_dir, 'namedfields.v'), 'module namedfields
pub struct Fields {
pub:
	i64 i64 @[json: "number"]
	string string
	bool bool
}
pub fn value() Fields { return Fields{ i64: 42, string: "text", bool: true } }
pub struct Embedded {
	Fields
pub:
	extra string
}
')!
	source := os.join_path(root, 'main.v')
	program := 'import json2
import namedfields
import os
fn main() {
	assert os.getpid() > 0
	value := namedfields.value()
	println(json2.encode(value))
	println(json2.encode(namedfields.Embedded{ Fields: value, extra: "more" }))
	\$for field in namedfields.Fields.fields { assert !field.is_embed }
}
'
	// The warm build also checks os's implicit closure runtime after an entry edit.
	warm_program := program.replace('os.getpid() > 0', 'positive(os.getpid())') +
		'\nfn positive(n int) bool { return n > 0 }\n'
	expected := '{"number":42,"string":"text","bool":true}\n' +
		'{"number":42,"string":"text","bool":true,"extra":"more"}'
	output := os.join_path(root, 'program')
	mut compiler_args := ['-memory-limit', '2048M', '-gc', 'none', '-cc', 'cc', '-show-timings']
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang' || asan_glibc {
			compiler_args << ['-d', 'glibc']
		}
		if job in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] {
			// These JSON cache builds do not exercise signal handling.
			compiler_args << ['-d', 'no_segfault_handler']
		}
	}
	// Both initial builds read the same source. Only the cold build populates the cache.
	os.write_file(source, program)!
	uncached_output := os.join_path(root, 'uncached')
	uncached_job := spawn cmdexec.run_in_merged_with_env(@VEXE, [...compiler_args, '-nocache',
		'-o', uncached_output, source], '', environment)
	args := [...compiler_args, '-o', output, source]
	cold := cmdexec.run_in_merged_with_env(@VEXE, args, '', environment)
	uncached := uncached_job.wait()
	check_named_fields_build('uncached', uncached, uncached_output, environment, expected)
	check_named_fields_build('cold', cold, output, environment, expected)

	os.write_file(source, warm_program)!
	warm := cmdexec.run_in_merged_with_env(@VEXE, args, '', environment)
	check_named_fields_build('warm', warm, output, environment, expected)
}

fn check_named_fields_build(mode string, build os.Result, output string, environment map[string]string, expected string) {
	assert build.exit_code == 0, '${mode}: ${build.output}'
	parsed := build.output.all_after_last('parsed .v files').trim_space().all_before(' ').int()
	if mode == 'cold' {
		assert parsed > 1, build.output
		assert build.output.contains('Caching module namedfields...'), build.output
		assert os.walk_ext(environment['V3CACHE'], '.vh').any(os.file_name(it).starts_with('namedfields_'))
	} else if mode == 'warm' {
		assert !build.output.contains('Caching module '), build.output
		assert !build.output.contains('V3 module cache miss'), build.output
		assert !build.output.contains('V3 module cache object miss'), build.output
		assert !build.output.contains('V3 module cache dependency miss'), build.output
		assert !build.output.contains('V3 module cache fallback'), build.output
		// Only the entry should be parsed from source; imports must use cached headers.
		assert parsed == 1, build.output
	}
	run := cmdexec.run_in_merged_with_env(output, [], '', environment)
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == expected, '${mode}: ${run.output}'
}

fn test_meta_type_return_diagnostics() ! {
	meta_review_expect_batched_failures('type_runtime', '@[comptime]\nfn word() type { return u32 }', {
		'runtime_call': 'fn main() { _ := word() }'
	}, {
		'runtime_call.v:1:': 'can only be called at compile time'
	})!
	meta_review_expect_batched_failures('type_missing_attribute', '', {
		'missing_attribute': 'fn word() type { return u32 }\nfn main() {}'
	}, {
		'missing_attribute.v:1:': 'only `comptime` functions can return `type`'
	})!
	meta_review_expect_batched_failures('type_value', '', {
		'value_annotation': 'type Word = $comptime(42)\nfn main() {}'
	}, {
		'value_annotation.v:1:': 'expected a type'
	})!
}

fn test_meta_struct_builder_diagnostics() ! {
	meta_review_expect_batched_failures('struct_fields', "@[comptime]\nfn record(name string) type { mut s := $struct() s.add_field('x', int) s.add_field(name, int) return s }", {
		'duplicate': "type Duplicate = $comptime(record('x'))\nfn main() {}"
		'invalid':   "type Invalid = $comptime(record('1st'))\nfn main() {}"
		'value':     "@[comptime]\nfn bad() type { mut s := $struct() s.add_field('x', 1) return s }\ntype Bad = $comptime(bad())\nfn main() {}"
	}, {
		'duplicate.v:1:': 'duplicate field'
		'invalid.v:1:':   'invalid field name'
		'value.v:3:':     'expected a field type'
	})!
}
