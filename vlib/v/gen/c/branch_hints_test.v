import os

const vexe = @VEXE

fn test_likely_unlikely_and_propagation_emit_branch_hints() {
	root := os.join_path(os.vtmp_dir(), 'v_cgen_branch_hints_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(root, 'hints.v')
	c_out := os.join_path(root, 'hints.c')
	exe_out := os.join_path(root, 'hints_bin')
	code := [
		'fn step(x int) !int {',
		'\tif _unlikely_(x < 0) {',
		"\t\treturn error('neg')",
		'\t}',
		'\tif _likely_(x > 0) {',
		'\t\treturn x + 1',
		'\t}',
		'\treturn 0',
		'}',
		'fn void_step(x int) ! {',
		'\tif _unlikely_(x < 0) {',
		"\t\treturn error('neg')",
		'\t}',
		'}',
		'fn run_steps(n int) !int {',
		'\tmut total := 0',
		'\tfor i in 0 .. n {',
		'\t\tvoid_step(i)!',
		'\t\tv := step(i)!',
		'\t\ttotal += v',
		'\t}',
		'\treturn total',
		'}',
		'fn main() {',
		'\tmut arr := [4]int{}',
		'\tarr[2] = 40',
		'\tsum := run_steps(3) or { -1 }',
		'\tprintln(arr[2] + sum)',
		'}',
	].join('\n') + '\n'
	os.write_file(src, code) or { panic(err) }

	c_res := os.exec([vexe, '-gc', 'none', '-o', c_out, src])
	assert c_res.exit_code == 0, c_res.output
	generated := os.read_file(c_out) or { panic(err) }

	assert generated.contains('#define _likely_(x) __builtin_expect(!!(x), 1)'), 'missing _likely_ macro'
	assert generated.contains('#define _unlikely_(x) __builtin_expect(!!(x), 0)'), 'missing _unlikely_ macro'
	assert generated.contains('if (_unlikely_(x < 0))'), generated
	assert generated.contains('if (_likely_(x > 0))'), generated
	assert generated.contains('if (_unlikely_(!__Oo_'), generated
	assert generated.contains('if (_likely_(__Oo_'), generated

	bin_res := os.exec([vexe, '-gc', 'none', '-cc', 'cc', '-o', exe_out, src])
	assert bin_res.exit_code == 0, bin_res.output
	run_res := os.exec([exe_out])
	assert run_res.exit_code == 0, run_res.output
	assert run_res.output.trim_space() == '45', run_res.output
}
