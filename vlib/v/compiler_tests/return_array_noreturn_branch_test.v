// vtest ownership
import os

const return_array_noreturn_source = r"@[noreturn]
fn stop() {
	panic('unexpected branch')
}

fn match_array(n int) []int {
	return match n {
		1 { [1, 2] }
		else { panic('unknown kind') }
	}
}

fn if_array(ok bool) []int {
	return if ok { [3, 4] } else { stop() }
}

fn match_result(n int) ![]int {
	return match n {
		1 { [5, 6] }
		else { exit(1) }
	}
}

fn if_result(ok bool) ![]int {
	return if ok { [7, 8] } else { stop() }
}

fn main() {
	assert match_array(1) == [1, 2]
	assert if_array(true) == [3, 4]
	assert match_result(1)! == [5, 6]
	assert if_result(true)! == [7, 8]
}
"

fn test_return_array_noreturn_branches() {
	root := os.join_path(os.vtmp_dir(), 'return_array_noreturn_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, return_array_noreturn_source)!
	for flags in [[]string{}, ['-autofree'], ['-ownership']] {
		out := os.exec([@VEXE, '-nocache', '-gc', 'none', ...flags, 'run', source])
		assert out.exit_code == 0, '${flags}: ${out.output}'
	}
}
