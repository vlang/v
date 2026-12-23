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
