import os

fn test_fmt_checks_and_writes_preserve_crlf() {
	root := os.join_path(os.vtmp_dir(), 'skill_fmt_crlf_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'main.v')
	expected := "fn main() {\r\n\tprintln('hello')\r\n}\r\n"
	os.write_file(path, expected)!
	checked := os.exec([@VEXE, 'fmt', '-verify', path])
	assert checked.exit_code == 0, checked.output
	os.write_file(path, expected.replace('\t', ''))!
	formatted := os.exec([@VEXE, 'fmt', '-w', path])
	assert formatted.exit_code == 0, formatted.output
	assert os.read_file(path)! == expected
}
