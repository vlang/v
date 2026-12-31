// vtest ownership
import os

// A noreturn branch of a returned `if` or `match` has no array value to retain.
const noreturn_array_source = 'fn sizes(kind string) []int {
	return match kind {
		"small" { [1, 2] }
		else { panic("unknown kind") }
	}
}

fn checked(kind string) ![]int {
	return match kind {
		"small" { [1, 2] }
		else { panic("unknown kind") }
	}
}

fn cond(k int) []int {
	return if k > 0 { [1, 2] } else { exit(1) }
}

fn main() {
	println(sizes("small"))
	println(checked("small")!)
	println(cond(1))
}
'

fn test_ownership_noreturn_array_return() {
	dir := os.join_path(os.vtmp_dir(), 'ownership_noreturn_array_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, noreturn_array_source)!
	flags := ['-ownership', '-autofree']
	binaries := flags.map(os.join_path(dir, 'main${it}.exe'))
	mut builds := []thread os.Result{}
	for i, flag in flags {
		builds << spawn os.exec([@VEXE, flag, '-o', binaries[i], source])
	}
	for i, res in builds.wait() {
		flag := flags[i]
		assert res.exit_code == 0, '${flag}: ${res.output}'
		run := os.exec([binaries[i]])
		assert run.exit_code == 0, '${flag}: ${run.output}'
		assert run.output.contains('[1, 2]'), '${flag}: ${run.output}'
	}
}
