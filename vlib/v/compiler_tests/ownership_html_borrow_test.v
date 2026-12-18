import os

fn test_ownership_html_escape_and_unescape_borrow_owned_strings() {
	root := os.join_path(os.vtmp_dir(), 'ownership_html_borrow_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import encoding.html

fn main() {
	text := "<one>".to_owned()
	assert html.escape(text) == "&lt;one&gt;"
	assert text == "<one>"
	escaped := "&lt;one&gt;".to_owned()
	assert html.unescape(escaped) == "<one>"
	assert escaped == "&lt;one&gt;"
	plain := "one".to_owned()
	assert html.escape(plain) == "one"
	assert html.unescape(plain) == "one"
	assert plain == "one"
}
')!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'none', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
	}
}
