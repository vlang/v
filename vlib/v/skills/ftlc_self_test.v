import os
import v.cmdexec

fn test_ftlc_self_build_runs_a_v_program() {
	$if !macos || !arm64 {
		return
	}
	os.find_abs_path_of_executable('ftlc') or { return }
	root := os.join_path(os.vtmp_dir(), 'ftlc_self_test_${os.getpid()}')
	os.mkdir(root, mode: 0o700)!
	defer {
		os.rmdir_all(root) or {}
	}
	for name in ['vlib', 'cmd', 'thirdparty', 'v.mod'] {
		os.symlink(os.join_path(os.dir(@VEXE), name), os.join_path(root, name))!
	}
	compiler := os.join_path(root, 'v-ftlc')
	clean := ['-u', 'VFLAGS', '-u', 'VEXE', '-u', 'CC', 'VTMP=${root}']
	build := cmdexec.run_with_timeout('env', [...clean, @VEXE, 'self', '-cc', 'ftlc', '-showcc',
		'-o', compiler], 600000)
	assert build.exit_code == 0, build.output
	assert build.output.contains('cmd/tools/ftlc/self.c'), build.output
	hello := os.join_path(os.dir(@VEXE), 'examples', 'hello_world.v')
	run := cmdexec.run_with_timeout('env', [...clean, compiler, '-nocache', 'run', hello], 120000)
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'Hello, World!', run.output
}
