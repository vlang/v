import arrays.parallel
import os
import v.cmdexec
import v.tempname

fn bytes_lowering_function(source string, name string) string {
	marker := '${name}('
	for line in source.split_into_lines() {
		if line.len > 0 && !line[0].is_space() && line.contains(marker) && line.ends_with(' {') {
			return source.all_after(line).all_before('\n}')
		}
	}
	panic('missing generated function ${name}')
}

fn build_string_fixtures(root string, source string, modes []string) []string {
	mut binaries := []string{cap: modes.len}
	mut commands := [][]string{cap: modes.len}
	for i, mode in modes {
		binary := os.join_path(root, 'program_${i}' + $if windows { '.exe' } $else { '' })
		binaries << binary
		compiler := if mode == '-prod' && @CCOMPILER in ['tinyc', 'tcc'] {
			'cc'
		} else {
			@CCOMPILER
		}
		mut args := [@VEXE, '-no-retry-compilation', '-nocache', '-cc', compiler]
		if mode != '' { args << mode.split(' ') }
		args << ['-o', binary, source]
		commands << args
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 4)
	for i, result in results {
		assert result.exit_code == 0, '${modes[i]}: ${result.output}'
	}
	return binaries
}

fn test_string_bytes_lowering_preserves_snapshots_and_effects() {
	root := os.join_path(os.vtmp_dir(), 'string_bytes_lowering_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.cp(os.join_path(os.dir(@FILE), 'testdata', 'string_bytes_lowering.vv'), source)!
	generated := os.join_path(root, 'main.c')
	codegen := os.exec([@VEXE, '-nocache', '-o', generated, source])
	assert codegen.exit_code == 0, codegen.output
	c := os.read_file(generated)!
	for name in ['byte_sum', 'byte_find', 'byte_control', 'literal_loop', 'small_set', 'large_set',
		'not_set', 'empty_set', 'contains_set', 'wide_small', 'wide_large'] {
		body := bytes_lowering_function(c, name)
		assert !body.contains('string__bytes('), '${name}: ${body}'
	}
	assert bytes_lowering_function(c, 'large_set').contains('string__contains_u8(')
	for name in ['snapshot_loop', 'callback_loop', 'mutable_loop', 'scalar_alias_loop',
		'local_alias_loop', 'unsafe_function_loop'] {
		assert bytes_lowering_function(c, name).contains('string__bytes('), name
	}
	modes := ['', '-prod', '-autofree']
	binaries := build_string_fixtures(root, source, modes)
	for i, mode in modes {
		binary := binaries[i]
		ran := os.exec([binary])
		assert ran.exit_code == 0, '${mode}: ${ran.output}'
		assert ran.output.trim_space() == 'ok', ran.output
	}
}

fn slice_consumer_function(source string, name string) string {
	for line in source.split_into_lines() {
		if line.len > 0 && !line[0].is_space() && line.contains('${name}(') && line.ends_with(' {') {
			return source.all_after(line).all_before('\n}')
		}
	}
	panic('missing generated function ${name}')
}

fn test_immediate_string_slice_consumers() {
	root := os.join_path(os.vtmp_dir(), 'string_slice_consumers_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.cp(os.join_path(os.dir(@FILE), 'testdata', 'string_slice_consumers.vv'), source)!
	generated := os.join_path(root, 'main.c')
	codegen := os.exec([@VEXE, '-nocache', '-o', generated, source])
	assert codegen.exit_code == 0, codegen.output
	c := os.read_file(generated)!
	for name in ['slice_equal', 'slice_reversed', 'slice_unequal', 'slice_open', 'slice_empty',
		'slice_unicode', 'emit_range', 'emit_open', 'copy_range', 'discarded_copy', 'ordered_equal',
		'ordered_write', 'ordered_copy', 'guarded_equal', 'guarded_or', 'snapshot_header'] {
		body := slice_consumer_function(c, name)
		assert body.contains('string__substr_borrowed('), '${name}: ${body}'
		assert !body.contains('string__substr('), '${name}: ${body}'
	}
	// Nested copies keep their owning snapshot and original position.
	for name in ['nested_copy', 'copy_after_read'] {
		body := slice_consumer_function(c, name)
		assert body.contains('string__substr('), '${name}: ${body}'
		assert !body.contains('string__substr_borrowed('), '${name}: ${body}'
	}
	assert slice_consumer_function(c, 'emit_range').contains('write_string_borrowed(')
	// Rewritten propagation expressions lack the source ancestry needed by the
	// immediate-consumer proof and deliberately retain the ordinary slice.
	for name in ['saved_slice', 'stored_slice', 'compare_variable', 'retained_slice', 'deferred_slice',
		'propagated_bound', 'custom_builder'] {
		assert slice_consumer_function(c, name).contains('string__substr('), name
	}
	modes := ['', '-prod', '-autofree', '-gc none']
	binaries := build_string_fixtures(root, source, modes)
	for i, mode in modes {
		binary := binaries[i]
		run_args := if mode == '-autofree' { [binary, 'ownership'] } else { [binary] }
		ran := os.exec(run_args)
		assert ran.exit_code == 0 && ran.output.trim_space() == 'ok', '${mode}: ${ran.output}'
		for consumer in ['equal', 'write', 'copy'] {
			for bounds in [['-1', '2'], ['0', '4'], ['2', '1'], ['4', '4'], ['0', '-1']] {
				invalid := os.exec([binary, consumer, ...bounds])
				assert invalid.exit_code != 0, '${mode} ${consumer} ${bounds}: ${invalid.output}'
				assert invalid.output.contains('out of bounds'), invalid.output
				assert !invalid.output.contains('after-invalid-range'), invalid.output
			}
		}
		empty := os.exec([binary, 'empty', '4', '4'])
		assert empty.exit_code != 0 && empty.output.contains('out of bounds'), empty.output
	}
	$if !windows {
		// Newly selected private consumers must also survive module-cache reuse.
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

fn cfor_render_project(name string, main_src string) string {
	root := os.join_path(os.vtmp_dir(), 'v_${name}_${tempname.unique_token()}')
	os.mkdir(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: '${name}' }\n") or { panic(err) }
	os.write_file(os.join_path(root, 'row.html'), '@{render(row)}') or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), main_src) or { panic(err) }
	bin := os.join_path(root, 'app')
	// -nocache: both subtests build a project with an anonymous fn returned from get_render;
	// sharing the module cache across them collides their `anon_fn` symbols in a cached object
	// (a pre-existing cache quirk unrelated to capture collection).
	compile := os.exec([@VEXE, os.join_path(root, 'main.v'), '-b', 'c', '-nocache', '-o', bin])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output
	run := os.exec([bin])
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
	src := "module main\n\nfn get_render() fn (string) string {\n\treturn fn (s string) string {\n\t\treturn 'R:' + s\n\t}\n}\n\nfn build(row string) string {\n\tmut result := ''\n\tmut i := 0\n\tfor render := get_render(); i < 1; i++ {\n\t\tresult = ('[' + \$tmpl('row.html') + ']').replace('\\n', '')\n\t}\n\treturn result\n}\n\nfn main() {\n\tprintln(build('abc'))\n}\n"
	out := cfor_render_project('tmpl_c_style_for_init_capture', src)
	assert out == '[R:abc]'
}

// The same must hold for a multi-init C-style loop (`for i, render := 0, get_render(); ...`),
// where each `:=` binding is in scope for the body.
fn test_c_style_for_multi_init_binding_is_captured() {
	src := "module main\n\nfn get_render() fn (string) string {\n\treturn fn (s string) string {\n\t\treturn 'R:' + s\n\t}\n}\n\nfn build(row string) string {\n\tmut result := ''\n\tfor i, render := 0, get_render(); i < 1; i++ {\n\t\tresult = ('[' + \$tmpl('row.html') + ']').replace('\\n', '')\n\t}\n\treturn result\n}\n\nfn main() {\n\tprintln(build('abc'))\n}\n"
	out := cfor_render_project('tmpl_c_style_for_multi_init_capture', src)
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
	mut roots := []string{}
	mut commands := [][]string{}
	for expression in expressions {
		root, source := meta_string_fixture('limits', 'fn render() string {
	value := 1
	text := "x"
	amount := 1.0
	return ${expression}
}
const result = $comptime(render())
fn main() { println(result) }
')!
		roots << root
		commands << ['-o', os.join_path(root, 'program.c'), source]
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return cmdexec.run_with_timeout(@VEXE, args, 180_000)
	}, workers: 4)
	for root in roots {
		os.rmdir_all(root)!
	}
	for i, result in results {
		expression := expressions[i]
		assert result.exit_code != 0, expression
		assert !result.output.contains('timed out'), result.output
		assert result.output.contains('16 MiB value limit'), result.output
		assert result.output.contains('main.v:'), result.output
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
