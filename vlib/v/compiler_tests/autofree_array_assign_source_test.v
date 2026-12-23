import arrays.parallel
import os

// Put the caller first so even a serial check needs the return summary.
const autofree_array_assign_source = 'fn main() {
	eprintln("BEGIN assign")
	mut t := 0
	for i in 0 .. 10 {
		mut a := make(3)
		b := make(4 + i)
		unsafe {
			a = b
		}
		t += a.len
	}
	eprintln("END assign")
	assert t == 85
	eprintln("BEGIN used_after")
	mut u := 0
	for _ in 0 .. 3 {
		mut a := make(2)
		b := make(5)
		unsafe {
			a = b
		}
		u += a.len + b.len
	}
	eprintln("END used_after")
	assert u == 30
}

fn make(n int) []int {
	mut a := []int{cap: n}
	for i in 0 .. n {
		a << i
	}
	return a
}
'

fn test_autofree_frees_array_assign_source_at_scope_end() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_assign_source_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_array_assign_source)!
	mut extra_args := []string{}
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		extra_args << ['-cflags', '-fsanitize=address -g']
	}
	modes := [['-no-parallel'], []string{}]
	mut commands := [][]string{}
	for i, mode in modes {
		output := os.join_path(root, 'program_${i}')
		commands << [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, ...extra_args, '-o', output, 'run', source]
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 2)
	for i, out in results {
		mode := modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		// Per iteration the replaced `a`, the clone in `a` and the source `b` are
		// freed, in both the serial and the parallel transform.
		expected_assign := 30
		expected_used := 9
		assign := out.output.all_after('BEGIN assign\n').all_before('END assign\n')
		assert assign.count('free ptr:') == expected_assign, '${mode}: ${out.output}'
		used := out.output.all_after('BEGIN used_after\n').all_before('END used_after\n')
		assert used.count('free ptr:') == expected_used, '${mode}: ${out.output}'
	}
}
