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
