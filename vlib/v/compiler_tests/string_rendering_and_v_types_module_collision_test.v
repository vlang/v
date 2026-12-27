import arrays.parallel
import os
import v.cmdexec
import v.tempname

struct StringFixtures {
mut:
	binaries []string
	source   string
	headers  []string
}

fn (c StringFixtures) body(name string) string {
	marker := '${name}('
	for line in c.headers {
		if line.contains(marker) {
			// Slice just this body, without copying the rest of the translation unit.
			header := c.source.index(line) or { panic('missing header for ${name}') }
			start := header + line.len
			end := c.source.index_after('\n}', start) or { panic('unterminated function ${name}') }
			return c.source[start..end]
		}
	}
	panic('missing generated function ${name}')
}

const string_fixtures = &StringFixtures{}
const string_fixture_root = os.join_path(os.vtmp_dir(), 'string_fixtures_${tempname.unique_token()}')
const string_fixture_modes = ['', '-prod', '-autofree', '-gc none']

// Keep the slice fixture's original arguments, including the no-argument path
// that checks evaluation order. Run the byte checks in a separate process.
fn write_string_fixtures(root string) ! {
	os.mkdir_all(root)!
	for name, entry in {
		'string_bytes_lowering':  'run_bytes'
		'string_slice_consumers': 'run_slices'
	} {
		source := os.read_file(os.join_path(@DIR, 'testdata', '${name}.vv'))!
		os.write_file(os.join_path(root, '${name}.v'), source.replace_once('fn main()', 'fn ${entry}()'))!
	}
	os.write_file(os.join_path(root, 'main.v'), "import os

fn main() {
	if os.args.len == 2 && os.args[1] == 'bytes' {
		run_bytes()
	} else {
		run_slices()
	}
}
")!
}

// Tests run sequentially. Build and index the C on first use so either test can run alone.
fn build_string_fixtures() !&StringFixtures {
	mut fixtures := string_fixtures
	if fixtures.binaries.len > 0 {
		return fixtures
	}
	root := string_fixture_root
	mut binaries := []string{cap: string_fixture_modes.len}
	mut commands := [][]string{cap: string_fixture_modes.len}
	mut generated := ''
	for i, mode in string_fixture_modes {
		binary := os.join_path(root, 'program_${i}' + $if windows { '.exe' } $else { '' })
		binaries << binary
		compiler := if mode == '-prod' && @CCOMPILER in ['tinyc', 'tcc'] {
			'cc'
		} else {
			@CCOMPILER
		}
		mut args := [@VEXE, '-no-retry-compilation', '-nocache', '-cc', compiler]
		if mode == '' {
			// Inspect the C used for the default executable.
			args << ['-b', 'c']
			generated = binary + '.c'
		} else {
			args << mode.split(' ')
		}
		args << ['-o', binary, root]
		commands << args
	}
	assert generated != '', 'missing default string fixture build'
	write_string_fixtures(root)!
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 4)
	for i, result in results {
		assert result.exit_code == 0, '${string_fixture_modes[i]}: ${result.output}'
	}
	c := os.read_file(generated)!
	fixtures.headers = c.split_into_lines().filter(it.len > 0 && !it[0].is_space() && it.ends_with(' {'))
	fixtures.source = c
	fixtures.binaries = binaries
	return fixtures
}

fn test_string_bytes_lowering_preserves_snapshots_and_effects() {
	c := build_string_fixtures()!
	for name in ['byte_sum', 'byte_find', 'byte_control', 'literal_loop', 'small_set', 'large_set',
		'not_set', 'empty_set', 'contains_set', 'wide_small', 'wide_large'] {
		body := c.body(name)
		assert !body.contains('string__bytes('), '${name}: ${body}'
	}
	assert c.body('large_set').contains('string__contains_u8(')
	for name in ['snapshot_loop', 'callback_loop', 'mutable_loop', 'scalar_alias_loop',
		'local_alias_loop', 'unsafe_function_loop'] {
		assert c.body(name).contains('string__bytes('), name
	}
	for i, mode in string_fixture_modes {
		binary := c.binaries[i]
		ran := os.exec([binary, 'bytes'])
		assert ran.exit_code == 0, '${mode}: ${ran.output}'
		assert ran.output.trim_space() == 'ok', ran.output
	}
}

fn test_immediate_string_slice_consumers() {
	c := build_string_fixtures()!
	for name in ['slice_equal', 'slice_reversed', 'slice_unequal', 'slice_open', 'slice_empty',
		'slice_unicode', 'emit_range', 'emit_open', 'copy_range', 'discarded_copy', 'ordered_equal',
		'ordered_write', 'ordered_copy', 'guarded_equal', 'guarded_or', 'snapshot_header'] {
		body := c.body(name)
		assert body.contains('string__substr_borrowed('), '${name}: ${body}'
		assert !body.contains('string__substr('), '${name}: ${body}'
	}
	// Nested copies keep their owning snapshot and original position.
	for name in ['nested_copy', 'copy_after_read'] {
		body := c.body(name)
		assert body.contains('string__substr('), '${name}: ${body}'
		assert !body.contains('string__substr_borrowed('), '${name}: ${body}'
	}
	assert c.body('emit_range').contains('write_string_borrowed(')
	// Rewritten propagation expressions lack the source ancestry needed by the
	// immediate-consumer proof and deliberately retain the ordinary slice.
	for name in ['saved_slice', 'stored_slice', 'compare_variable', 'retained_slice', 'deferred_slice',
		'propagated_bound', 'custom_builder'] {
		assert c.body(name).contains('string__substr('), name
	}
	for i, mode in string_fixture_modes {
		binary := c.binaries[i]
		run_args := if mode == '-autofree' { [binary, 'ownership'] } else { [binary] }
		ran := os.exec(run_args)
		assert ran.exit_code == 0 && ran.output.trim_space() == 'ok', '${mode}: ${ran.output}'
		mut invalid_commands := [][]string{}
		for consumer in ['equal', 'write', 'copy'] {
			for bounds in [['-1', '2'], ['0', '4'], ['2', '1'], ['4', '4'], ['0', '-1']] {
				invalid_commands << [binary, consumer, ...bounds]
			}
		}
		invalid_commands << [binary, 'empty', '4', '4']
		invalid_results := parallel.amap(invalid_commands, fn (args []string) os.Result {
			return os.exec(args)
		}, workers: 4)
		for j, invalid in invalid_results {
			assert invalid.exit_code != 0, '${mode} ${invalid_commands[j]}: ${invalid.output}'
			assert invalid.output.contains('out of bounds'), invalid.output
			assert !invalid.output.contains('after-invalid-range'), invalid.output
		}
	}
	$if !windows {
		// Newly selected private consumers must also survive module-cache reuse.
		root := os.join_path(os.vtmp_dir(), 'string_slice_consumers_${os.getpid()}')
		os.mkdir_all(root)!
		defer { os.rmdir_all(root) or {} }
		source := os.join_path(root, 'main.v')
		os.cp(os.join_path(@DIR, 'testdata', 'string_slice_consumers.vv'), source)!
		compiler := if @CCOMPILER in ['tinyc', 'tcc'] { 'cc' } else { @CCOMPILER }
		binary := os.join_path(root, 'cached')
		for _ in 0 .. 2 {
			built := os.exec(['env', 'V3CACHE=${os.join_path(root, 'cache')}', @VEXE,
				'-no-retry-compilation', '-cc', compiler, '-o', binary, source])
			assert built.exit_code == 0, built.output
			ran := os.exec([binary])
			assert ran.exit_code == 0 && ran.output.trim_space() == 'ok', ran.output
		}
	}
}

fn test_builder_interpolation_codegen_and_runtime() {
	dir := os.join_path(os.vtmp_dir(), 'builder_interpolation_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	os.cp(os.join_path(@VMODROOT, 'vlib/v/compiler_tests/testdata/builder_interpolation.vv'), source)!
	binary := os.join_path(dir, 'program')
	mut commands := [[@VEXE, '-nocache', '-b', 'c', '-o', binary, 'run', source]]
	for i, flags in [['-gc', 'none'], ['-prod'], ['-autofree']] {
		mut args := [@VEXE, '-nocache']
		args << flags
		$if tinyc {
			if '-prod' in flags {
				// TinyCC rejects production builds; retain the production case with GCC.
				args << ['-cc', 'gcc']
			}
		}
		args << ['-o', os.join_path(dir, 'variant_${i}'), 'run', source]
		commands << args
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 4)
	for i, result in results {
		assert result.exit_code == 0, '${commands[i]}: ${result.output}'
		assert result.output.trim_space() == 'ok', result.output
	}
	code := os.read_file(binary + '.c')!
	line := code.all_after('void append_line(').all_after('void append_line(').all_before('\n}')
	assert line.contains('v_i64_buf('), line
	assert line.contains('v_builder_parts_alias('), line
	assert !line.contains('int__str('), line
	assert code.contains('v_f64_exp_buf(')
	assert code.contains('v_numeric_pad_buf(')
}

fn test_character_interpolation_with_static_width() {
	dir := os.join_path(os.vtmp_dir(), 'v_string_interp_char_format_${tempname.unique_token()}')
	os.mkdir(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source_file := os.join_path(dir, 'main.v')
	os.write_file(source_file, "fn main() {
	println('|\${u8(`f`):1c}|')
	println('|\${u8(`f`):3c}|')
	println('|\${u8(`f`):-3c}|')
}
") or {
		panic(err)
	}
	bin := os.join_path(dir, 'app')
	compile := os.exec([@VEXE, '-nocache', source_file, '-o', bin])
	assert compile.exit_code == 0, compile.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '|f|\n|  f|\n|f  |'
}

// Written as a raw string so the escapes reach the compiler under test as typed.
const nested_it_program = r"fn main() {
	b := 'B'
	tags := ['a', 'b']
	println('1:' + 'p ${tags.map('--\${it}').join(',')}')
	println('2:' + 'p ${tags.map('--${it}').join(',')}')
	println('3:' + 'p ${tags.map('--' + it).join(',')}')
	println('4:' + 'p ${tags.filter(it != 'b').map('<\${it}>').join(',')}')
	println('5:' + 'L ${'a ${b}'}')
}
"

// A `${it}` that reaches the transform still encoded in a string literal's text has
// no binding to rename: `it` belongs to the enclosing `map`/`filter`, whose lowering
// renames it while walking the parsed body. Expanding it anyway synthesized an `it`
// that no declaration reached, and the generated C failed to build with
// `use of undeclared identifier 'it'`, which made V fall back to the stable compiler.
fn test_escaped_it_interpolation_in_map_body_compiles() {
	dir := os.join_path(os.vtmp_dir(), 'v_nested_escaped_map_it_interp_${tempname.unique_token()}')
	os.mkdir(dir)!
	defer { os.rmdir_all(dir) or {} }
	bin := os.join_path(dir, 'v_nested_escaped_map_it_interp_input')
	source_file := bin + '.v'
	os.write_file(source_file, nested_it_program) or { panic(err) }
	compile := os.exec([@VEXE, '-nocache', source_file, '-o', bin])
	assert compile.exit_code == 0, compile.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	lines := run.output.trim_space().split_into_lines()
	assert lines.len == 5, run.output
	// the escaped form keeps the dollar the source asked to print
	assert lines[0] == r'1:p --${it},--${it}', run.output
	// an unescaped nested interpolation still resolves the `map` binding
	assert lines[1] == '2:p --a,--b', run.output
	assert lines[2] == '3:p --a,--b', run.output
	assert lines[3] == r'4:p <${it}>', run.output
	// deeper nesting keeps expanding
	assert lines[4] == '5:L a B', run.output
}

const cfor_render_root = os.join_path(os.vtmp_dir(), 'v_cfor_render_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(string_fixture_root) or {}
	os.rmdir_all(cfor_render_root) or {}
}

const cfor_render_source = r"module main

import os

fn get_render() fn (string) string {
	return fn (s string) string {
		return 'R:' + s
	}
}

fn build_single(row string) string {
	mut result := ''
	mut i := 0
	for render := get_render(); i < 1; i++ {
		result = ('[' + $tmpl('row.html') + ']').replace('\n', '')
	}
	return result
}

fn build_multi(row string) string {
	mut result := ''
	for i, render := 0, get_render(); i < 1; i++ {
		result = ('[' + $tmpl('row.html') + ']').replace('\n', '')
	}
	return result
}

fn main() {
	match os.args[1] {
		'single' { println(build_single('abc')) }
		'multi' { println(build_multi('abc')) }
		else { panic('unknown capture case') }
	}
}
"

// Build on first use so either capture test can run independently.
fn cfor_render_project(variant string) !string {
	root := cfor_render_root
	bin := os.join_path(root, 'app' + $if windows { '.exe' } $else { '' })
	if !os.is_file(bin) {
		os.mkdir(root)!
		os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'cfor_render' }")!
		os.write_file(os.join_path(root, 'row.html'), '@{render(row)}')!
		main_path := os.join_path(root, 'main.v')
		os.write_file(main_path, cfor_render_source)!
		compile := os.exec([@VEXE, main_path, '-b', 'c', '-nocache', '-o', bin])
		assert compile.exit_code == 0, compile.output
		assert !compile.output.contains('C compilation failed'), compile.output
	}
	run := os.exec([bin, variant])
	assert run.exit_code == 0, run.output
	return run.output.trim_space()
}

// A `$tmpl()` used as a subexpression of `+` is lowered to a nested immediately-invoked
// closure; v3 closures do not auto-capture, so the closure must explicitly capture the locals
// the template references. When the template `@{render(row)}` sits in the body of a C-style
// loop whose init declares the callee (`for render := get_render(); ...`), the loop-init
// binding must be registered as an in-scope local so the callee is captured — otherwise it is
// misclassified as a top-level helper and the generated closure references an undefined
// `render`.
fn test_c_style_for_init_binding_is_captured() {
	out := cfor_render_project('single')!
	assert out == '[R:abc]'
}

// The same must hold for a multi-init C-style loop (`for i, render := 0, get_render(); ...`),
// where each `:=` binding is in scope for the body.
fn test_c_style_for_multi_init_binding_is_captured() {
	out := cfor_render_project('multi')!
	assert out == '[R:abc]'
}

const interface_callbacks_vexe = @VEXE
const interface_callbacks_compile_timeout_ms = i64(120_000)
const interface_callbacks_run_timeout_ms = i64(10_000)

struct InterfaceCallbackCase {
	name     string
	source   string
	expected string
}

fn test_comptime_interface_callbacks_without_direct_call_warmup() {
	work_dir := os.join_path(os.temp_dir(), 'v_interface_callbacks_${os.getpid()}')
	os.mkdir_all(work_dir) or { panic(err) }
	eprintln('[interface callbacks] compiler: ${interface_callbacks_vexe}')
	eprintln('[interface callbacks] fixtures and logs: ${work_dir}')
	// Use the compiler running this test, rather than silently rebuilding it.
	cases := [
		InterfaceCallbackCase{
			name:     'auto_str'
			source:   $embed_file('testdata/comptime_interface_callbacks/auto_str.vv').to_string()
			expected: "IFoo(Foo{\n    name: 'you should see this'\n})\n".repeat(3).trim_space()
		},
		InterfaceCallbackCase{
			name:     'method_call'
			source:   $embed_file('testdata/comptime_interface_callbacks/method_call.vv').to_string()
			expected: 'you should see this\n'.repeat(3).trim_space()
		},
	]
	callback_source := $embed_file('testdata/comptime_interface_callbacks/callbacks.vv').to_string()
	case_failures := parallel.amap(cases, fn [work_dir, callback_source] (case InterfaceCallbackCase) []string {
		mut failures := []string{}
		project := os.join_path(work_dir, case.name)
		module_dir := os.join_path(project, 'callbacks')
		os.mkdir_all(module_dir) or { panic(err) }
		os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'interface_callbacks' }\n") or {
			panic(err)
		}
		os.write_file(os.join_path(module_dir, 'callbacks.v'), callback_source) or { panic(err) }
		main_file := os.join_path(project, 'main.v')
		os.write_file(main_file, case.source) or { panic(err) }
		for mode in ['serial', 'default'] {
			mut args := ['-nocache']
			if mode == 'serial' {
				args << '-no-parallel'
			}
			output := os.join_path(project, 'program_${mode}')
			args << ['-o', output, main_file]
			compile := interface_callbacks_run('${case.name}/${mode}: compile',
				interface_callbacks_vexe, args, interface_callbacks_compile_timeout_ms,
				os.join_path(project, '${mode}_compile.log'))
			if compile.exit_code != 0 {
				failures << '${case.name}/${mode}: compilation failed (exit ${compile.exit_code})\n${compile.output}'
				continue
			}
			run := interface_callbacks_run('${case.name}/${mode}: run', output, []string{},
				interface_callbacks_run_timeout_ms, os.join_path(project, '${mode}_run.log'))
			actual := run.output.replace('\r\n', '\n').trim_space()
			if run.exit_code != 0 || actual != case.expected {
				failures << '${case.name}/${mode}: exit ${run.exit_code}\nexpected:\n${case.expected}\nactual:\n${actual}'
			}
		}
		return failures
	}, workers: 2)
	mut failures := []string{}
	for messages in case_failures {
		failures << messages
	}
	// Exercise both failures even when auto-str fails first: the issue comments
	// also report a panic when invoking an interface method from the callback.
	// Keep the reproducer and command logs on failure instead of deleting them.
	if failures.len > 0 {
		eprintln('[interface callbacks] failed; fixtures and logs retained in ${work_dir}')
	} else {
		os.rmdir_all(work_dir) or {}
	}
	assert failures.len == 0, failures.join('\n\n')
}

fn interface_callbacks_run(stage string, program string, args []string, timeout_ms i64, log_path string) os.Result {
	command := cmdexec.display(program, args)
	header := '${stage}\ncommand: ${command}\ntimeout: ${timeout_ms}ms\n'
	eprintln('[interface callbacks] ${stage} (timeout ${timeout_ms}ms)')
	eprintln('> ${command}')
	os.write_file(log_path, header) or { panic(err) }
	// The existing runner drains both pipes and kills the process group on
	// timeout, including compiler descendants that could otherwise keep it open.
	result := cmdexec.run_with_timeout(program, args, timeout_ms)
	os.write_file(log_path, '${header}exit: ${result.exit_code}\n${result.output}') or { panic(err) }
	eprintln('[interface callbacks] ${stage}: exit ${result.exit_code}')
	if result.exit_code != 0 {
		eprintln(result.output)
	}
	return result
}

fn test_reflected_method_can_call_html_parser() {
	root := os.join_path(os.vtmp_dir(), 'reflected_method_html_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.cp(@VEXEROOT + '/vlib/v/compiler_tests/testdata/reflected_method_html.vv', source)!
	modes := ['parallel', 'serial', 'cached']
	builds := parallel.amap(modes, fn [root, source] (mode string) os.Result {
		output := os.join_path(root, 'app_${mode}' + $if windows { '.exe' } $else { '' })
		mut args := [@VEXE, '-o', output]
		if mode != 'cached' {
			args << '-nocache'
		}
		if mode == 'serial' {
			args << '-no-parallel'
		}
		args << source
		return os.exec(args)
	}, workers: 3)
	for i, mode in modes {
		output := os.join_path(root, 'app_${mode}' + $if windows { '.exe' } $else { '' })
		compiled := builds[i]
		assert compiled.exit_code == 0, compiled.output
		assert !compiled.output.contains('unsupported node kind'), compiled.output
		run := os.exec([output])
		assert run.exit_code == 0, run.output
	}
}

fn test_meta_aggregate_strings_match_runtime() {
	root := os.join_path(os.vtmp_dir(), 'meta_strings_${tempname.unique_token()}')
	os.mkdir_all(os.join_path(root, 'stringhelper'))!
	defer { os.rmdir_all(root) or {} }
	os.cp(os.join_path(@DIR, 'testdata', 'meta', 'strings.vv'), os.join_path(root, 'main.v'))!
	os.cp(os.join_path(@DIR, 'testdata', 'meta', 'stringhelper.vv'),
		os.join_path(root, 'stringhelper', 'stringhelper.v'))!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'meta_strings' }")!
	output := os.join_path(root, 'program')
	build := cmdexec.run_with_timeout(@VEXE, ['-nocache', '-b', 'c', '-o', output,
		os.join_path(root, 'main.v')], 180_000)
	assert build.exit_code == 0, build.output
	run := cmdexec.run_with_timeout(output, [], 30_000)
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'meta aggregate strings ok', run.output
}

fn meta_string_fixture(name string, source string) !(string, string) {
	root := os.join_path(os.vtmp_dir(), 'meta_strings_${name}_${tempname.unique_token()}')
	os.mkdir_all(root)!
	path := os.join_path(root, 'main.v')
	os.write_file(path, source)!
	return root, path
}

fn test_meta_formatted_strings_enforce_limits_before_allocating() {
	expressions := [
		'"\${value:16777217}"',
		'"\${text:16777217r}"',
		'"\${value:999999999999999999999999999999999999}"',
		'"\${amount:.16777217f}"',
	]
	// Keep one source file per expression so each limit error can be checked separately.
	mut calls := []string{}
	for i, _ in expressions {
		calls << 'println(result_${i})'
	}
	root, _ := meta_string_fixture('limits', 'fn main() {\n${calls.join('\n')}\n}\n')!
	defer { os.rmdir_all(root) or {} }
	for i, expression in expressions {
		os.write_file(os.join_path(root, 'limit_${i}.v'), 'fn render_${i}() string {
	value := 1
	text := "x"
	amount := 1.0
	return ${expression}
}
const result_${i} = $comptime(render_${i}())
')!
	}
	result := cmdexec.run_with_timeout(@VEXE, ['-o', os.join_path(root, 'program.c'), root], 180_000)
	assert result.exit_code != 0, result.output
	assert !result.output.contains('timed out'), result.output
	errors := result.output.split_into_lines().filter(it.contains(': error: '))
	for i, expression in expressions {
		assert errors.any(it.contains('limit_${i}.v:') && it.contains('16 MiB value limit')), '${expression}: ${result.output}'
	}
}

fn test_meta_dynamic_formatting_rejects_shadowing_runtime_inputs() {
	root, source := meta_string_fixture('runtime_width', 'const width = 8
fn render(width int) string {
	return $comptime("\${42:(width)}")
}
fn main() { println(render(4)) }
')!
	defer {
		os.rmdir_all(root) or {}
	}
	result := cmdexec.run_with_timeout(@VEXE, ['-o', os.join_path(root, 'program.c'), source], 180_000)
	assert result.exit_code != 0, result.output
	assert result.output.contains('runtime binding `width`'), result.output
}

fn test_meta_string_rendering_preserves_skipped_branches() {
	root, source := meta_string_fixture('skip', 'struct Bomb {}
fn (value Bomb) str() string { panic("untaken custom str") }
fn render() string {
	if false {
		value := 1
		return "\${value:16777217}"
	}
	if false { return [Bomb{}].str() }
	return "ok"
}
const text = $comptime(render())
fn main() { assert text == "ok" }
')!
	defer {
		os.rmdir_all(root) or {}
	}
	result := cmdexec.run_with_timeout(@VEXE, ['-o', os.join_path(root, 'program'), 'run', source], 180_000)
	assert result.exit_code == 0, result.output
}

fn test_meta_string_generators_do_not_survive_materialization() {
	root, source := meta_string_fixture('prune', 'struct Entry { name string count int }
fn meta_only_string_report() string {
	code := u32(42)
	values := [1, 2, 3]
	counts := {"v": 2}
	entry := Entry{"V", 3}
	return "\${code:04x}|\${values}|\${counts}|\${entry}"
}
const text = $comptime(meta_only_string_report())
fn main() { assert text.starts_with("002a|[1, 2, 3]|") }
')!
	defer {
		os.rmdir_all(root) or {}
	}
	output := os.join_path(root, 'program')
	result := cmdexec.run_with_timeout(@VEXE, ['-nocache', '-b', 'c', '-o', output, 'run', source], 180_000)
	assert result.exit_code == 0, result.output
	c_source := os.read_file(output + '.c')!
	for line in c_source.split_into_lines() {
		if line.contains('"') || line.trim_space().starts_with('//') {
			continue
		}
		assert !line.contains('meta_only_string_report('), line
	}
}

fn test_v_types_uses_its_own_multi_return_type() {
	root := os.join_path(os.vtmp_dir(), 'v_types_module_collision_${os.getpid()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	modules := os.join_path(root, 'modules')
	other_types := os.join_path(modules, 'types')
	os.mkdir_all(other_types)!
	os.write_file(os.join_path(other_types, 'types.v'), 'module types\npub struct Type {}\n')!

	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import v.types as vtypes

fn main() {
	data := vtypes.MultiReturnData{
		types: [vtypes.Type(vtypes.Void{})]
	}
	assert data.types[0] is vtypes.Void
}
')!
	output := os.join_path(root, 'probe')
	result := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-o', output, source], root, {
		'VMODULES': modules
	})
	assert result.exit_code == 0, result.output
}
