module optimize

import os

// Covers the SSA rewrite classes that must preserve execution results:
// left-zero multiplication, wide-integer branch truthiness, and joins where
// only one predecessor constrains a value.
const o3_diff_fixture = '
fn zero_mul(x int) int {
	return 0 * x + 7
}
fn wide_truth(x int) int {
	if x != 0 {
		return 42
	}
	return 0
}
fn one_sided_join(flag bool, x int) int {
	mut y := x
	if flag {
		if y < 10 {
			y++
		}
	}
	return zero_mul(y) + wide_truth(y) + y
}
fn main() {
	for x in [0, 1, 2, 3, 9, 10, 11, -1] {
		println(zero_mul(x))
		println(wide_truth(x))
		println(one_sided_join(true, x))
		println(one_sided_join(false, x))
	}
}
'

fn test_native_o3_matches_unoptimized_execution() {
	$if linux && amd64 {
		root := os.join_path(os.vtmp_dir(), 'o3_diff_${os.getpid()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		src := os.join_path(root, 'prog.v')
		os.write_file(src, o3_diff_fixture)!
		mut results := []string{cap: 3}
		for i, role in ['c', 'base', 'o3'] {
			out := os.join_path(root, 'prog_${role}')
			os.setenv('V3_SSA_O3', if i == 2 { '1' } else { '0' }, true)
			mut args := [@VEXE, '-prod', '-nocache']
			if role != 'c' {
				args << ['-b', 'amd64']
			}
			args << ['-o', out, src]
			build := os.exec(args)
			assert build.exit_code == 0, build.output
			run := os.exec([out])
			assert run.exit_code == 0, run.output
			results << run.output
		}
		assert results[1] == results[0], 'native baseline differs from C backend'
		assert results[2] == results[0], 'native O3 differs from C backend'
		assert results[0].trim_space().split_into_lines().len == 32
	}
}
