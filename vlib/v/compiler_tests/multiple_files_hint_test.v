import arrays.parallel
import os
import v.tempname

// test_a_single_file_of_a_multi_file_project_suggests_the_folder validates the
// notice that points `v main.v` at `v .`, when sibling files hold the symbols.
fn test_a_single_file_of_a_multi_file_project_suggests_the_folder() {
	root := os.join_path(os.vtmp_dir(), 'v3 multiple files hint ${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	main_file := os.join_path(root, 'main.v')
	os.write_file(main_file, 'module main\n\nfn main() {\n\tbanner()\n}\n')!
	os.write_file(os.join_path(root, 'banner.v'), 'module main\n\npub fn banner() {}\n')!
	// All invocations read the same sources until the sibling checks below.
	suppressed := [['-json-errors'], ['-n'], ['-message-limit', '0'], ['-message-limit', '1']]
	mut commands := [
		[@VEXE, main_file, '-o', os.join_path(root, 'single')],
		[@VEXE, root, '-o', os.join_path(root, 'folder')],
		[@VEXE, '-message-limit', '2', main_file, '-o', os.join_path(root, 'limited')],
	]
	for i, flags in suppressed {
		commands << [@VEXE, ...flags, main_file, '-o', os.join_path(root, 'suppressed_${i}')]
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 4)
	single := results[0]
	assert single.exit_code != 0, single.output
	assert single.output.contains('unknown function: banner'), single.output
	assert single.output.contains('If the code of your project is in a folder with multiple .v files'), single.output
	assert single.output.contains('instead of'), single.output
	assert single.output.contains('v ${os.quoted_path(root)}'), single.output
	assert single.output.contains('v ${os.quoted_path(main_file)}'), single.output
	// The suggested command compiles the project.
	folder := results[1]
	assert folder.exit_code == 0, folder.output
	limited := results[2]
	assert limited.output.contains('multiple .v files'), limited.output
	for i, result in results[3..] {
		assert result.exit_code != 0, result.output
		assert !result.output.contains('multiple .v files'), result.output
		if suppressed[i].last() == '0' {
			assert result.output == '', result.output
		} else {
			assert result.output.contains('unknown function: banner'), result.output
		}
	}

	// A sibling cannot add a missing struct field or change an imported module.
	for body, expected in {
		'struct Item { a int }\nfn main() { _ := Item{ bad: 1 } }': 'unknown field `bad`'
		'import os\nfn main() { os.no_such_function() }':           'unknown function: os.no_such_function'
	} {
		os.write_file(main_file, 'module main\n${body}\n')!
		result := os.exec([@VEXE, main_file])
		assert result.exit_code != 0, result.output
		assert result.output.contains(expected), result.output
		assert !result.output.contains('multiple .v files'), result.output
	}
}
