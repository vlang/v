import os

fn test_download_builds_with_ownership() {
	root := os.join_path(os.vtmp_dir(), 'vdownload_ownership_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vdownload.v')
	binary := os.join_path(root, 'vdownload') + $if windows { '.exe' } $else { '' }
	build := os.exec([@VEXE, '-gc', 'none', '-ownership', '-o', binary, source])
	assert build.exit_code == 0, build.output
	result := os.exec([binary, '--version'])
	assert result.exit_code == 0, result.output
	assert result.output.contains('0.0.1'), result.output
}
