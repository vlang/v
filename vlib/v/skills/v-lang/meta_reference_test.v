import os
import v.cmdexec
import v.tempname

// Compile-time execution uses a helper compiler that the launcher builds on first use. Build the
// same helper once, unoptimized and with its own time limit, and call it directly, so that
// no test spends its own time limit building cmd/v.
// The launcher itself is covered by cmd/v/tests/meta_compiler_test.v.
const meta_compiler_dir = os.join_path(os.vtmp_dir(), 'meta_reference_compiler_${tempname.unique_token()}')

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

fn test_meta_reference_executes_a_function_in_normal_builds() {
	root := os.join_path(os.vtmp_dir(), 'meta_reference_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn sum_to(n int) int {
	mut total := 0
	for i in 1 .. n + 1 { total += i }
	return total
}
const total = $comptime(sum_to(10))
fn main() { assert total == 55 }
')!
	plain := cmdexec.run_with_timeout(@VEXE, ['-o', os.join_path(root, 'plain.c'), source], 180_000)
	assert plain.exit_code == 0, plain.output
	meta := cmdexec.run_with_timeout(meta_compiler(), ['-o', os.join_path(root, 'program'), 'run',
		source], 180_000)
	assert meta.exit_code == 0, meta.output
	os.write_file(source, 'fn runtime_value(n int) int { return $comptime(n + 1) }
fn main() { println(runtime_value(2)) }
')!
	runtime := cmdexec.run_with_timeout(meta_compiler(), ['-o', os.join_path(root, 'runtime.c'),
		source], 180_000)
	assert runtime.exit_code != 0
	assert runtime.output.contains('compile-time evaluation failed'), runtime.output
}

fn test_meta_reference_formats_strings_and_aggregates() {
	root := os.join_path(os.vtmp_dir(), 'meta_reference_strings_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'struct Label { name string }
fn (label Label) str() string { return "label:" + label.name }
struct Report { labels []Label counts map[string]int }
fn render() string {
	code := u32(42)
	width := 6
	precision := 2
	amount := 3.5
	labels := [Label{"V"}]
	counts := {"v": 2}
	report := Report{labels, counts}
	return "\${code:04x}|\${amount:(width).(precision)f}|\${labels}|\${counts}|\${report}|" + labels.str()
}
const text = $comptime(render())
fn main() {
	assert text == render()
	assert text.starts_with("002a|  3.50|")
	assert text.contains("label:V")
}
')!
	result := cmdexec.run_with_timeout(@VEXE, ['-o', os.join_path(root, 'program'), 'run', source], 180_000)
	assert result.exit_code == 0, result.output
}

fn test_meta_reference_rejects_indeterminate_layouts() {
	root := os.join_path(os.vtmp_dir(), 'meta_reference_layout_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'struct Empty {}
const size = $comptime(sizeof(Empty))
fn main() { println(size) }
')!
	empty := cmdexec.run_with_timeout(meta_compiler(), ['-o', os.join_path(root, 'empty.c'), source], 180_000)
	assert empty.exit_code != 0
	assert empty.output.contains('empty aggregate layout depends on the target C compiler'), empty.output
	os.write_file(source, 'const size = $comptime(sizeof(voidptr))
fn main() { println(size) }
')!
	cross := cmdexec.run_with_timeout(meta_compiler(), ['-os', 'cross', '-o',
		os.join_path(root, 'portable.c'), source], 180_000)
	assert cross.exit_code != 0
	assert cross.output.contains('portable C'), cross.output
}

fn test_meta_reference_rejects_checked_overflow_only_for_compile_time_execution() {
	root := os.join_path(os.vtmp_dir(), 'meta_reference_overflow_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	output := os.join_path(root, 'rejected.c')
	os.write_file(source, 'fn main() { assert $comptime(42) == 42 }\n')!
	message := 'does not support `-check-overflow`'
	for compiler in [@VEXE, meta_compiler()] {
		result := cmdexec.run_with_timeout(compiler, ['-check-overflow', '-o', output, source],
			180_000)
		assert result.exit_code != 0, result.output
		assert result.output.contains(message), result.output
		assert !os.exists(output)
	}
	vmeta := meta_compiler()
	environment, timed_out := cmdexec.run_merged_timed_with_env(vmeta, ['-o', output, source], 180_000, {
		'VFLAGS': '-check-overflow'
	}, false)
	assert !timed_out, environment.output
	assert environment.exit_code != 0, environment.output
	assert environment.output.contains(message), environment.output
	assert !os.exists(output)
	os.write_file(source, '@[comptime]
fn answer() int { return 42 }
const value = answer()
fn main() { assert value == 42 }
')!
	attributed := cmdexec.run_with_timeout(@VEXE, ['-check-overflow', '-o', output, source],
		180_000)
	assert attributed.exit_code != 0, attributed.output
	assert attributed.output.contains(message), attributed.output
	assert !os.exists(output)
	os.write_file(source, '@[comptime]
fn answer() int { return 42 }
fn main() { assert answer() == 42 }
')!
	ordinary := cmdexec.run_with_timeout(@VEXE, ['-check-overflow', '-o',
		os.join_path(root, 'ordinary'), 'run', source], 180_000)
	assert ordinary.exit_code == 0, ordinary.output
}

fn test_meta_reference_rejects_error_alias_interface_conversion() {
	root := os.join_path(os.vtmp_dir(), 'meta_reference_error_alias_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	fixture := os.join_path(@DIR, '..', '..', 'tests', 'testdata', 'meta_review', 'error_alias.vv')
	os.cp(fixture, source)!
	result := cmdexec.run_with_timeout(meta_compiler(), ['-o', os.join_path(root, 'rejected.c'),
		source], 180_000)
	assert result.exit_code != 0, result.output
	assert result.output.contains('error alias `AliasError` cannot be converted to an interface'), result.output
}
