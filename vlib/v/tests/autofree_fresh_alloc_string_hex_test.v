import os

// Integer `hex()`/`hex_full()` and user helpers wrapping `tos(malloc_noscan(...))`
// return a string over a freshly allocated buffer, which -autofree must free.
const autofree_fresh_alloc_string_hex_source = "module main

import os

@[inline]
fn make(n int) string {
	return unsafe { tos(malloc_noscan(n), n) }
}

fn text(n int) string {
	if n == 0 {
		return '0'
	}
	return make(n)
}

fn main() {
	hex := u32(171).hex()
	println(hex)
	println(u8(2).hex())
	println(int(20).hex_full())
	println(text(os.args.len + 4).len)
}
"

fn test_autofree_fresh_alloc_string_hex() {
	root := os.join_path(os.vtmp_dir(), 'autofree_fresh_alloc_hex_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_fresh_alloc_string_hex_source) or { panic(err) }
	expected := 'ab\n02\n00000014\n5'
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
