import os

fn test_bin2v_ownership_keeps_context_across_files() {
	root := os.join_path(os.vtmp_dir(), 'vbin2v_ownership_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vbin2v.v')
	binary := os.join_path(root, 'bin2v') + $if windows { '.exe' } $else { '' }
	build := os.exec([@VEXE, '-gc', 'none', '-ownership', '-o', binary, source])
	assert build.exit_code == 0, build.output
	first := os.join_path(root, 'first.bin')
	empty := os.join_path(root, 'empty.bin')
	second := os.join_path(root, 'second.bin')
	os.write_file(first, 'ab')!
	os.write_file(empty, '')!
	os.write_file(second, 'cd')!
	result := os.exec([binary, first, empty, second])
	assert result.exit_code == 0, result.output
	assert result.output.contains('const first_bin = [u8(97), 98]!'), result.output
	assert result.output.contains('const empty_bin_len = 0'), result.output
	assert result.output.contains('const empty_bin = []u8{}'), result.output
	assert result.output.contains('const second_bin = [u8(99), 100]!'), result.output
}
