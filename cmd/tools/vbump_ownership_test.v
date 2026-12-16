import os

fn test_bump_ownership_reuses_options_for_multiple_files() {
	root := os.join_path(os.vtmp_dir(), 'vbump_ownership_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vbump.v')
	binary := os.join_path(root, 'vbump') + $if windows { '.exe' } $else { '' }
	build := os.exec([@VEXE, '-gc', 'none', '-ownership', '-o', binary, source])
	assert build.exit_code == 0, build.output
	first := os.join_path(root, 'first.txt')
	second := os.join_path(root, 'second.txt')
	for path in [first, second] {
		os.write_file(path, 'version: "1.2.3"\n')!
	}
	// The launcher includes the tool name in vbump's arguments.
	result := os.exec([binary, 'bump', '--patch', first, second])
	assert result.exit_code == 0, result.output
	assert os.read_file(first)! == 'version: "1.2.4"\n'
	assert os.read_file(second)! == 'version: "1.2.4"\n'
}
