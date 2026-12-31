import os
import v.compiler_tests.testdir

fn write_hint_project(dir string, body string) !string {
	os.mkdir(dir)!
	main_file := os.join_path(dir, 'main.v')
	os.write_file(main_file, 'module main\n${body}\n')!
	os.write_file(os.join_path(dir, 'banner.v'), 'module main\n\npub fn banner() {}\n')!
	return main_file
}

// test_a_single_file_of_a_multi_file_project_suggests_the_folder validates the
// notice that points `v main.v` at `v .`, when sibling files hold the symbols.
fn test_a_single_file_of_a_multi_file_project_suggests_the_folder() ! {
	tmp := testdir.create('v3 multiple files hint')!
	defer { os.rmdir_all(tmp) or {} }
	root := os.join_path(tmp, 'project')
	main_file := write_hint_project(root, '\nfn main() {\n\tbanner()\n}')!

	// Keep the unrelated errors in their own projects so no check rewrites another's input.
	field_file := write_hint_project(os.join_path(tmp, 'field'), 'struct Item { a int }\nfn main() { _ := Item{ bad: 1 } }')!
	module_file := write_hint_project(os.join_path(tmp, 'imported'), 'import os\nfn main() { os.no_such_function() }')!

	// Let the folder build run alongside up to three single-file checks.
	folder_job := spawn os.exec([@VEXE, root, '-o', os.join_path(root, 'folder')])
	imported_job := spawn os.exec([@VEXE, module_file])
	limited_job := spawn os.exec([@VEXE, '-message-limit', '2', main_file, '-o',
		os.join_path(root, 'limited')])
	single := os.exec([@VEXE, main_file, '-o', os.join_path(root, 'single')])
	field := os.exec([@VEXE, field_file])
	imported := imported_job.wait()
	limited := limited_job.wait()
	folder := folder_job.wait()
	assert single.exit_code != 0, single.output
	assert single.output.contains('unknown function: banner'), single.output
	assert single.output.contains('If the code of your project is in a folder with multiple .v files'), single.output
	assert single.output.contains('instead of'), single.output
	assert single.output.contains('v ${os.quoted_path(root)}'), single.output
	assert single.output.contains('v ${os.quoted_path(main_file)}'), single.output
	// The suggested command compiles the project.
	assert folder.exit_code == 0, folder.output
	assert limited.output.contains('multiple .v files'), limited.output
	// A sibling cannot add a missing struct field or change an imported module.
	assert field.exit_code != 0, field.output
	assert field.output.contains('unknown field `bad`'), field.output
	assert !field.output.contains('multiple .v files'), field.output
	assert imported.exit_code != 0, imported.output
	assert imported.output.contains('unknown function: os.no_such_function'), imported.output
	assert !imported.output.contains('multiple .v files'), imported.output

	suppressed := [['-json-errors'], ['-n'], ['-message-limit', '0'], ['-message-limit', '1']]
	mut jobs := []thread os.Result{cap: suppressed.len}
	for i, flags in suppressed {
		jobs << spawn os.exec([@VEXE, ...flags, main_file, '-o', os.join_path(root, 'suppressed_${i}')])
	}
	for i, result in jobs.wait() {
		assert result.exit_code != 0, result.output
		assert !result.output.contains('multiple .v files'), result.output
		if suppressed[i].last() == '0' {
			assert result.output == '', result.output
		} else {
			assert result.output.contains('unknown function: banner'), result.output
		}
	}
}
