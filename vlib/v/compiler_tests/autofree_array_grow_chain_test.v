import os

// Under -autofree without a GC, the buffers that an array outgrows are freed with
// the array, also for struct fields and `mut` parameters, while copies of the array
// header taken before the growth stay readable until then.
fn test_autofree_frees_outgrown_array_buffers_with_the_array() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_grow_chain_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.cp(os.join_path(@VMODROOT, 'vlib/v/compiler_tests/testdata/autofree_array_grow_chain.vv'),
		source)!
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-d', 'track_heap', '-o', os.join_path(root, 'program'), 'run', source])
	assert out.exit_code == 0, out.output
	lines := out.output.trim_space().split_into_lines()
	assert lines.len >= 5, out.output
	assert lines[lines.len - 5..] == ['2000', '1000', '109', '105', 'ok'], out.output
}
