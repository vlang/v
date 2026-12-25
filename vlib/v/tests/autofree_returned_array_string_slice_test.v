import os

// A string slice `s[a..b]` appended to a local array copies the bytes, so the
// array returned from the function owns its string and the caller frees both.
const autofree_returned_array_string_slice_source = "module main

fn parts(s string) []string {
	mut out := []string{}
	out << s[3..5]
	return out
}

fn trimmed(s string) []string {
	mut out := []string{}
	out << s[3..5].trim_space()
	return out
}

fn main() {
	k := parts('abcdefgh')
	println(k[0])
	t := trimmed('abcdefgh')
	println(t[0])
}
"

fn test_autofree_returned_array_with_string_slice() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_str_slice_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_array_string_slice_source) or { panic(err) }
	expected := 'de\nde'
	base := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree', '-gc',
		'none']
	mut args := base.clone()
	args << ['run', source]
	out := os.exec(args)
	assert out.exit_code == 0, out.output
	assert out.output.trim_space().replace('\r\n', '\n') == expected, out.output
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		mut asan_args := base.clone()
		asan_args << ['-cc', 'clang', '-cflags', '-fsanitize=address -g', 'run', source]
		asan := os.exec(asan_args)
		assert asan.exit_code == 0, asan.output
		assert asan.output.contains(expected), asan.output
	}
}
