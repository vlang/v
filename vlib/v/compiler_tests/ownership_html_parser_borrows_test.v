import os

fn test_ownership_html_parser_preserves_input() {
	root := os.join_path(os.vtmp_dir(), 'ownership_html_parser_borrows_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import net.html

fn main() {
	markup := "<html><body>one</body></html>".to_owned()
	first := html.parse(markup)
	assert markup == "<html><body>one</body></html>"
	second := html.parse_checked(markup)!
	assert markup == "<html><body>one</body></html>"
	assert first.get_root().str() == markup
	assert second.get_root().str() == markup
}
')!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'none', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
	}
}
