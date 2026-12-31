import os

fn test_diff_detects_line_ending_changes() {
	root := os.join_path(os.vtmp_dir(), 'vdiff_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	a := os.join_path(root, 'a')
	b := os.join_path(root, 'b')
	cmd := [@VEXE, '-no-prod-options', 'diff', a, b]
	os.write_file(a, 'a\nb\n')!
	for data in ['a\nb\n', 'a\r\nb\r\n', 'a\nb', 'a\nc\n'] {
		os.write_file(b, data)!
		res := os.exec(cmd)
		if data == 'a\nb\n' {
			assert res.exit_code == 0 && res.output == '', res.output
		} else {
			assert res.exit_code == 1 && res.output.len > 0, res.output
			if data == 'a\nc\n' {
				assert res.output.contains('+c'), res.output
			}
		}
	}
}
