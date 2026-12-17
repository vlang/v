// Two files in one module can use the same typed template. The generated function
// name is keyed by the calling file, so the two private functions do not collide.
import os

fn test_typed_template_in_two_files_of_one_module() {
	root := os.join_path(os.vtmp_dir(), 'v_tmpl_html_two_files_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'tmpl_two_files' }\n")!
	os.write_file(os.join_path(root, 'shared.html'), '@params name string\n<p>\${name}</p>\n')!
	os.write_file(os.join_path(root, 'a.v'), "module main\n\nimport x.templating.html\n\nfn render_a(name string) html.Html {\n\treturn \$html('shared.html', name)\n}\n")!
	os.write_file(os.join_path(root, 'b.v'), "module main\n\nimport x.templating.html\n\nfn render_b(name string) html.Html {\n\treturn \$html('shared.html', name)\n}\n")!
	os.write_file(os.join_path(root, 'main.v'), "module main\n\nfn main() {\n\tprintln(render_a('<a>').str().trim_space())\n\tprintln(render_b('<b>').str().trim_space())\n}\n")!
	result := os.exec([@VEXE, '-nocache', '-gc', 'none', 'run', root])
	assert result.exit_code == 0, result.output
	assert result.output == '<p>&lt;a&gt;</p>\n<p>&lt;b&gt;</p>\n'
}
