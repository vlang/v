import os

fn test_doc_exports() {
	root := os.join_path(os.vtmp_dir(), 'doc_export_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'src')
	for name in ['first', 'second'] {
		dir := os.join_path(src, name)
		os.mkdir_all(dir)!
		os.write_file(os.join_path(dir, 'api.v'), 'module ${name}\n\npub fn ${name}_fn() {}\n')!
	}
	output := os.exec_opt([@VEXE, '-no-prod-options', 'doc', '-m', '-f', 'json', '-o', '-', src])!.output.trim_space()
	assert output.starts_with('[') && output.ends_with(']')
	assert output.contains('first_fn') && output.contains('second_fn')
	page := os.join_path(root, 'api.html')
	args := [@VEXE, '-no-prod-options', 'doc', '-o', page, os.join_path(src, 'first')]
	os.exec_opt(args)!
	assert os.is_file(page)
	assert os.is_file(os.join_path(root, '.vdoc-assets'))
	style := os.join_path(root, 'doc.css')
	os.write_file(style, '/* custom */')!
	os.exec_opt(args)!
	assert os.read_file(style)! == '/* custom */'
}
