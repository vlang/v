import os
import v.cmdexec
import v.tempname

fn test_meta_reference_executes_a_function_only_with_the_flag() {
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
	assert plain.exit_code != 0
	assert plain.output.contains('requires `-meta`'), plain.output
	meta := cmdexec.run_with_timeout(@VEXE, ['-meta', '-o', os.join_path(root, 'program'), 'run',
		source], 180_000)
	assert meta.exit_code == 0, meta.output
	os.write_file(source, 'fn runtime_value(n int) int { return $comptime(n + 1) }
fn main() { println(runtime_value(2)) }
')!
	runtime := cmdexec.run_with_timeout(@VEXE, ['-meta', '-o', os.join_path(root, 'runtime.c'),
		source], 180_000)
	assert runtime.exit_code != 0
	assert runtime.output.contains('compile-time evaluation failed'), runtime.output
}
