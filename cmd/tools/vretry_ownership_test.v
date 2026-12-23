import os

const retry_ownership_probe = 'vretry-ownership-probe'

fn testsuite_begin() {
	if os.args.len > 1 && os.args[1] == retry_ownership_probe {
		assert os.args[2..] == ['with space', 'other']
		println('retry probe')
		exit(1)
	}
}

fn test_retry_ownership_preserves_arguments_across_attempts() {
	root := os.join_path(os.vtmp_dir(), 'vretry_ownership_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vretry.v')
	binary := os.join_path(root, 'vretry') + $if windows { '.exe' } $else { '' }
	build := os.exec([@VEXE, '-gc', 'none', '-ownership', '-o', binary, source])
	assert build.exit_code == 0, build.output
	result := os.exec([binary, '-r', '2', '-d', '0', '--', os.executable(), retry_ownership_probe,
		'with space', 'other'])
	assert result.exit_code == 1, result.output
	assert result.output.count('retry probe') == 2, result.output
	assert result.output.contains('exceeded maximum number of retries (2)!'), result.output
	shell := os.exec([binary, '-r', '1', 'echo shell probe'])
	assert shell.exit_code == 0, shell.output
	assert shell.output.trim_space() == 'shell probe', shell.output
}
