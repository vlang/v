import os

fn test_ownership_markdown_preserves_source() {
	root := os.join_path(os.vtmp_dir(), 'ownership_markdown_borrows_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import x.markdown

fn main() {
	mut text := "# title".to_owned()
	html := markdown.to_html(text)
	assert text == "# title"
	plain := markdown.to_plaintext(text)
	assert text == "# title"
	mut md := markdown.Markdown.new()
	assert md.convert(text) == html
	assert text == "# title"
	assert md.convert_plaintext(text) == plain
	assert text == "# title"
	doc := md.parse(text)
	assert text == "# title"
	text = "replacement".to_owned()
	assert html.contains("<h1>title</h1>")
	assert plain.trim_space() == "# title"
	assert doc.children.len == 1
	assert doc.children[0].literal == "title"
	assert text == "replacement"
}
')!
	modes := [['-no-parallel'], []string{}]
	mut jobs := []thread os.Result{}
	for i, mode in modes {
		output := os.join_path(root, 'program_${i}')
		jobs << spawn os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'none', ...mode, '-o', output,
			'run', source])
	}
	results := jobs.wait()
	for i, out in results {
		assert out.exit_code == 0, '${modes[i]}: ${out.output}'
	}
}
