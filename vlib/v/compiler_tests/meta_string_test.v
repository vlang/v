import os
import v.cmdexec
import v.tempname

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
