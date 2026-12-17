import os

fn test_clean_ownership_preserves_inputs_between_passes() {
	root := os.join_path(os.vtmp_dir(), 'vclean_ownership_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	suffix := $if windows { '.exe' } $else { '' }
	binary := os.join_path(root, 'vclean' + suffix)
	source := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vclean.v')
	build := os.exec([@VEXE, '-gc', 'none', '-ownership', '-o', binary, source])
	assert build.exit_code == 0, build.output
	first := os.join_path(root, 'first.v')
	second := os.join_path(root, 'second.v')
	first_bin := os.join_path(root, 'first' + suffix)
	second_bin := os.join_path(root, 'second' + suffix)
	for path in [first, second, first_bin, second_bin] {
		os.write_file(path, 'fixture')!
	}
	dry := os.exec([binary, '-n', first, second])
	assert dry.exit_code == 0, dry.output
	assert os.is_file(first_bin) && os.is_file(second_bin)
	result := os.exec([binary, first, second])
	assert result.exit_code == 0, result.output
	assert !os.exists(first_bin) && !os.exists(second_bin)
	assert os.is_file(first) && os.is_file(second)
}
