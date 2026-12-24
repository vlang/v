import os

// `unsafe { rows.free() }` destroys the whole buffer, so a prior slice view must
// not suppress dropping the elements the caller still owns.
const autofree_array_free_after_slice_source = 'module main

struct Row {
	name string
}

@[manualfree]
fn count(n int) int {
	mut rows := []Row{}
	for i in 0 .. n {
		rows << Row{i.str()}
	}
	mut total := 0
	for i in 0 .. rows[1..].len {
		total += rows[i].name.len
	}
	unsafe { rows.free() }
	return total
}

fn main() {
	println(count(4))
}
'

fn test_autofree_array_free_after_slice() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_free_slice_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_array_free_after_slice_source) or { panic(err) }
	base := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree', '-gc',
		'none']
	mut args := base.clone()
	args << ['run', source]
	out := os.exec(args)
	assert out.exit_code == 0, out.output
	assert out.output.trim_space() == '3', out.output
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		mut asan_args := base.clone()
		asan_args << ['-cc', 'clang', '-cflags', '-fsanitize=address -g', 'run', source]
		asan := os.exec(asan_args)
		assert asan.exit_code == 0, asan.output
		assert asan.output.trim_space() == '3', asan.output
	}
}
