module modulecache

import os

fn test_veb_template_source_paths_include_partials() {
	root := os.join_path(os.vtmp_dir(), 'v_v3_tmpl_partials_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	template_dir := os.join_path(root, 'templates')
	os.mkdir_all(template_dir)!
	index := os.join_path(template_dir, 'index.html')
	partial := os.join_path(template_dir, 'partial.html')
	os.write_file(index, "one @include 'partial.html'\n")!
	os.write_file(partial, 'two\n')!
	source := os.join_path(root, 'main.v')
	os.write_file(source, "module main\nfn main() {\n\tx := \$tmpl('index.html')\n\tprintln(x)\n}\n")!
	paths := veb_template_source_paths(source, '')
	assert index in paths || os.real_path(index) in paths, paths.join(', ')
	assert partial in paths || os.real_path(partial) in paths, paths.join(', ')
}

fn test_veb_template_source_paths_include_nested_partials() {
	root := os.join_path(os.vtmp_dir(), 'v_v3_tmpl_nested_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	template_dir := os.join_path(root, 'templates')
	os.mkdir_all(template_dir)!
	os.write_file(os.join_path(template_dir, 'index.html'), "one @include 'mid.html'\n")!
	os.write_file(os.join_path(template_dir, 'mid.html'), "mid @include 'leaf.html'\n")!
	leaf := os.join_path(template_dir, 'leaf.html')
	os.write_file(leaf, 'leaf\n')!
	source := os.join_path(root, 'main.v')
	os.write_file(source, "module main\nfn main() {\n\tx := \$tmpl('index.html')\n\tprintln(x)\n}\n")!
	paths := veb_template_source_paths(source, '')
	assert leaf in paths || os.real_path(leaf) in paths, paths.join(', ')
}
