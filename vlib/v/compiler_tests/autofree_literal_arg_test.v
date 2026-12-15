import os

fn test_autofree_releases_fresh_literal_arguments() {
	root := os.join_path(os.vtmp_dir(), 'autofree_literal_arg_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.cp(os.join_path(@VMODROOT, 'vlib/v/compiler_tests/testdata/autofree_literal_arg.vv'),
		source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'track_heap', ...mode, '-o', os.join_path(root, 'program'), 'run',
			source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space() == '15\nPROBE DROP\nok', out.output
	}
}
