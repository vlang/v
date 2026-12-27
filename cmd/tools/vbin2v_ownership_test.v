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

fn test_bin2v_generated_identifiers_and_collisions() {
	root := os.join_path(os.vtmp_dir(), 'vbin2v_names_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'sub'))!
	defer { os.rmdir_all(root) or {} }
	cmd := [@VEXE, '-no-prod-options', 'bin2v', '-m', 'main']
	files := ['1 logo@2.bin', 'module', 'sub/1 logo@2.bin', '1-logo@2.bin', 'asset_module_len'].map(os.join_path(root, it))
	for path in files {
		os.write_file(path, 'ab')!
	}
	generated := os.exec([...cmd, files[0], files[1]])
	assert generated.exit_code == 0, generated.output
	path := os.join_path(root, 'main.v')
	os.write_file(path, generated.output + '\nfn main() { assert asset_1_logo_2_bin_len == asset_module_len }\n')!
	check := os.exec([@VEXE, '-check', path])
	assert check.exit_code == 0, check.output
	assert os.exec([...cmd, files[1], files[4]]).exit_code != 0
	for file in files[2..4] {
		assert os.exec([...cmd, files[0], file]).exit_code != 0
	}
}
