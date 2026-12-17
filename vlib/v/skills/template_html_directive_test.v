import os

// The v-lang and v-veb skills document `$html` as an escape-by-default template
// primitive with typed `@params`/`@html` composition and no veb tag sugar.
fn test_html_skill_escapes_and_composes_typed_templates() {
	root := os.join_path(os.temp_dir(), 'v_skill_html_template_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'skill_html_template' }\n")!
	os.write_file(os.join_path(root, 'page.html'), '@params name string\n.card {\n<p>\${name}</p>\n}\n')!
	os.write_file(os.join_path(root, 'card.html'), '@params item string\n<li>\${item}</li>\n')!
	os.write_file(os.join_path(root, 'layout.html'), "@params items []string\n<ul>\n@for item in items\n@html('card.html', item)\n@end\n</ul>\n")!
	os.write_file(os.join_path(root, 'main.v'), "module main\n\nimport x.templating.html\n\nfn page(name string) html.Html {\n\treturn \$html('page.html', name)\n}\n\nfn list() html.Html {\n\treturn \$html('layout.html', ['<a>'])\n}\n\nfn main() {\n\tprintln(page('<b>').str().trim_space())\n\tprintln(list().str().trim_space())\n\tprintln(html.raw('<i>raw</i>').str())\n}\n")!
	result := os.exec([@VEXE, '-nocache', '-gc', 'none', 'run', os.join_path(root, 'main.v')])
	assert result.exit_code == 0, result.output
	assert result.output == '.card {\n<p>&lt;b&gt;</p>\n}\n<ul>\n<li>&lt;a&gt;</li>\n\n</ul>\n<i>raw</i>\n'
}

// The v-veb skill documents that `$html` rejects `@include`, `@js` and `@css`, and that
// veb tag sugar is rendered literally there.
fn test_html_skill_rejects_veb_directives() {
	root := os.join_path(os.temp_dir(), 'v_skill_html_directives_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'skill_html_directives' }\n")!
	os.write_file(os.join_path(root, 'page.html'), "@include 'partial.html'\n@js 'x.js'\n@css 'x.css'\n")!
	os.write_file(os.join_path(root, 'partial.html'), '<p>partial</p>\n')!
	os.write_file(os.join_path(root, 'main.v'), "module main\n\nimport x.templating.html\n\nfn main() {\n\tprintln(\$html('page.html'))\n}\n")!
	result := os.exec([@VEXE, '-nocache', '-gc', 'none', 'run', os.join_path(root, 'main.v')])
	assert result.exit_code != 0, result.output
	assert result.output.contains('`@include` is not available in `\$html`'), result.output
	assert result.output.contains('`@js` is not supported in `\$html`'), result.output
	assert result.output.contains('`@css` is not supported in `\$html`'), result.output
}
