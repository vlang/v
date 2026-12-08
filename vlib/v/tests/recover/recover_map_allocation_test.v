import os

fn test_map_remains_usable_when_an_allocation_panics() ! {
	dir := os.join_path(os.vtmp_dir(), 'recover_map_alloc_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	bin := os.join_path(dir, 'map_failure' + $if windows { '.exe' } $else { '' })
	source := os.join_path(@VMODROOT, 'vlib/v/tests/recover/testdata/map_failure')
	// The allocator macros need to reach the builtin allocations in this build.
	mut flags := ['-nocache', '-gc', 'none']
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			flags << ['-glibc', '-d', 'no_segfault_handler']
		}
	}
	compile := os.exec([@VEXE, ...flags, '-o', bin, source])
	assert compile.exit_code == 0, compile.output
	// Run the allocation case and each deletion case with a fresh allocator.
	for args in [([]string{}), ['first-hole'], ['compact']] {
		run := os.exec([bin, ...args])
		assert run.exit_code == 0, '${args}: ${run.output}'
	}
}
