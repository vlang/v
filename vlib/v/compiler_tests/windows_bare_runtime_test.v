import os

// The Windows bare runtime builds a console executable without CRT startup:
// kernel32 is its only import, argv comes from the PEB, and the exit code is
// wmain's result. The C entry point is v_windows_entry (see startup.v).
fn test_windows_freestanding_hello_runs() {
	$if !windows {
		return
	}
	$if !amd64 {
		return
	}
	cc := os.find_abs_path_of_executable('gcc') or { return }
	root := os.join_path(os.vtmp_dir(), 'windows_bare_hello_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, "import os

fn main() {
	println('hello')
	println(os.args[0].ends_with('main.exe'))
	exit(7)
}
")!
	executable := os.join_path(root, 'main.exe')
	build := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-freestanding', '-cc', cc, '-o',
		executable, source])
	assert build.exit_code == 0, build.output
	run := os.exec([executable])
	assert run.exit_code == 7, run.output
	assert run.output == 'hello\ntrue\n', run.output
}
