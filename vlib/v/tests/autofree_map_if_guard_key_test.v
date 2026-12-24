import os

// The key of an `if v := m[key]` guard is only used for the lookup, so under
// -autofree a freshly built key must be released after `map__get_check`.
const autofree_map_if_guard_key_source = "module main

import os

fn find(m map[string]int, s string) int {
	if v := m[s + '!'] {
		return v
	}
	return 0
}

fn main() {
	m := {'xx!': 3}
	mut total := 0
	for _ in 0 .. 3 {
		total += find(m, 'x'.repeat(os.args.len + 1))
	}
	println(total)
}
"

fn test_autofree_map_if_guard_key() {
	root := os.join_path(os.vtmp_dir(), 'autofree_map_guard_key_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_map_if_guard_key_source) or { panic(err) }
	base := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree', '-gc',
		'none']
	mut args := base.clone()
	args << ['run', source]
	out := os.exec(args)
	assert out.exit_code == 0, out.output
	assert out.output.trim_space() == '9', out.output
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		mut asan_args := base.clone()
		asan_args << ['-cc', 'clang', '-cflags', '-fsanitize=address -g', 'run', source]
		asan := os.exec(asan_args)
		assert asan.exit_code == 0, asan.output
		assert asan.output.trim_space() == '9', asan.output
	}
}
