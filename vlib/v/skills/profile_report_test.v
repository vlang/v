import os

fn test_profile_tool_reads_compiler_output() {
	root := os.join_path(os.vtmp_dir(), 'profile_tool_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'report.txt')
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println("hello") }')!
	record := os.exec([@VEXE, '-profile', path, 'run', source])
	assert record.exit_code == 0, record.output
	for args in [['--filter', 'main__main', path], ['--base', path, path, '--filter', 'main__main']] {
		view := os.exec([@VEXE, '-no-prod-options', 'profile', ...args])
		assert view.exit_code == 0, view.output
		lines := view.output.trim_space().split_into_lines()
		assert lines.last().ends_with('main__main'), view.output
		if args[0] == '--base' {
			fields := lines.last().split_by_space()
			assert fields[0] == '0'
			assert fields[3..6] == ['0.000', '0.000', '0.000']
		}
	}
}
