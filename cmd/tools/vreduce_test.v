import os

fn test_reduce_nested_paths_and_timed_output() {
	root := os.join_path(os.vtmp_dir(), 'reduce_project_${os.getpid()}')
	before := os.getwd()
	os.mkdir_all(os.join_path(root, 'a'))!
	os.mkdir_all(os.join_path(root, 'b'))!
	os.chdir(root)!
	defer {
		os.chdir(before) or {}
		os.rmdir_all(root) or {}
	}
	os.write_file('v.mod', "Module { name: 'sample' }")!
	os.write_file('a/main.v', 'fn main() {}')!
	target := os.join_path(root, 'b', 'main.v')
	source := "\nfn main() {\n\tprintln(r'\\')\n\tunknown_reduce_marker()\n}\n// no final newline"
	os.write_file(target, source)!
	cmd := [@VEXE, '-no-prod-options', 'reduce', '--to', '15', '-m', 'unknown_reduce_marker']
	for flags in [[]string{}, ['--cp', '-c', '${os.quoted_path(@VEXE)} -check PATHb/main.v']] {
		result := os.exec([...cmd, ...flags, target])
		assert result.exit_code == 0, result.output
		assert !result.output.contains('string_reproduces is false'), result.output
		reduced := os.read_file('rpdc_main.v')!
		assert reduced.contains('unknown_reduce_marker'), result.output
		assert !reduced.contains('no final newline')
		os.rm('rpdc_main.v')!
	}
}
