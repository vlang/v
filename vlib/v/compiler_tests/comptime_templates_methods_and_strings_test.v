import os
import v.cmdexec
import v.tempname

fn cfor_render_project(name string, main_src string) string {
	root := os.join_path(os.vtmp_dir(), 'v3_${name}_${tempname.unique_token()}')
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
	mut failures := []string{}
	for case in cases {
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
	for mode in ['parallel', 'serial', 'cached'] {
		output := os.join_path(root, 'app' + $if windows { '.exe' } $else { '' })
		mut args := [@VEXE, '-o', output]
		if mode != 'cached' {
			args << '-nocache'
		}
		if mode == 'serial' {
			args << '-no-parallel'
		}
		args << source
		compiled := os.exec(args)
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
	for expression in [
		'"\${value:16777217}"',
		'"\${text:16777217r}"',
		'"\${value:999999999999999999999999999999999999}"',
		'"\${amount:.16777217f}"',
	] {
		root, source := meta_string_fixture('limits', 'fn render() string {
	value := 1
	text := "x"
	amount := 1.0
	return ${expression}
}
const result = $comptime(render())
fn main() { println(result) }
')!
		result := cmdexec.run_with_timeout(@VEXE, ['-o', os.join_path(root, 'program.c'), source], 180_000)
		os.rmdir_all(root)!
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
