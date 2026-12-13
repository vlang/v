import os
import v.tempname

// test_a_single_file_of_a_multi_file_project_suggests_the_folder validates the
// notice that points `v main.v` at `v .`, when sibling files hold the symbols.
fn test_a_single_file_of_a_multi_file_project_suggests_the_folder() {
	root := os.join_path(os.vtmp_dir(), 'v3_multiple_files_hint_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	main_file := os.join_path(root, 'main.v')
	os.write_file(main_file, 'module main\n\nfn main() {\n\tbanner()\n}\n')!
	os.write_file(os.join_path(root, 'banner.v'), 'module main\n\npub fn banner() {}\n')!
	single := os.exec([@VEXE, main_file, '-o', os.join_path(root, 'single')])
	assert single.exit_code != 0, single.output
	assert single.output.contains('unknown function: banner'), single.output
	assert single.output.contains('If the code of your project is in a folder with multiple .v files'), single.output
	assert single.output.contains('instead of'), single.output
	// The suggested command compiles the project.
	folder := os.exec([@VEXE, root, '-o', os.join_path(root, 'folder')])
	assert folder.exit_code == 0, folder.output
}
