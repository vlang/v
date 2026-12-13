import os

// Elements of owned local arrays (map, filter and literal results) that are returned,
// stored in an outer variable, appended to another array or kept in a global, directly or
// through a parameter, must stay live after the local array is released, and no block may
// be freed twice.
fn test_autofree_owned_array_elements_outlive_the_array() {
	root := os.join_path(os.vtmp_dir(), 'autofree_owned_array_escape_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.cp(os.join_path(@VMODROOT, 'vlib/v/compiler_tests/testdata/autofree_owned_array_escape.vv'),
		source)!
	mut extra_args := []string{}
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		extra_args << ['-cflags', '-fsanitize=address -g']
	}
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'track_heap', ...mode, ...extra_args, '-o',
			os.join_path(root, 'program'), 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space() == 'ok', '${mode}: ${out.output}'
	}
}
