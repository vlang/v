import os

fn test_bump_preserves_line_endings() ! {
	root := os.join_path(os.vtmp_dir(), 'skill_bump_crlf_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'v.mod')
	for contents in ["Module {\r\n\tversion: '1.2.3'\r\n}\r\n", "Module {\n\tversion: '1.2.3'\r\n}",
		"version = '1.2.3'"] {
		os.write_file(path, contents)!
		result := os.exec([@VEXE, '-no-prod-options', 'bump', '--patch', path])
		assert result.exit_code == 0, result.output
		assert os.read_file(path)! == contents.replace('1.2.3', '1.2.4')
	}
}

fn test_bump_clears_version_suffixes() ! {
	root := os.join_path(os.vtmp_dir(), 'skill_bump_suffix_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'v.mod')
	os.write_file(path, "version = '1.2.3-beta+build'")!
	result := os.exec([@VEXE, '-no-prod-options', 'bump', '--minor', path])
	assert result.exit_code == 0, result.output
	assert os.read_file(path)! == "version = '1.3.0'"
}
