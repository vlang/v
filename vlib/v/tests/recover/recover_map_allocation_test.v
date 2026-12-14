import os

const recovery_fixture_dir = os.join_path(@VMODROOT, 'vlib/v/tests/recover/testdata/map_failure')

fn recovery_compiler() []string {
	mut args := [@VEXE]
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			args << ['-glibc', '-d', 'no_segfault_handler']
		}
	}
	return args
}

fn test_map_remains_usable_when_an_allocation_panics() ! {
	dir := os.join_path(os.vtmp_dir(), 'recover_map_alloc_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	bin := os.join_path(dir, 'map_failure' + $if windows { '.exe' } $else { '' })
	// The allocator macros need to reach the builtin allocations in this build.
	compile := os.exec([...recovery_compiler(), '-nocache', '-gc', 'none', '-o', bin,
		recovery_fixture_dir])
	assert compile.exit_code == 0, compile.output
	// Run each case with a fresh allocator.
	for args in [([]string{}), ['first-hole'], ['compact'], ['persistent'], ['checked-zero']] {
		run := os.exec([bin, ...args])
		assert run.exit_code == 0, '${args}: ${run.output}'
	}
}

fn test_nonempty_zero_allocation_failures_unwind_before_returning_or_clearing_null() ! {
	$if gcboehm ? {
		dir := os.join_path(os.vtmp_dir(), 'recover_zero_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		bin := os.join_path(dir, 'test' + $if windows { '.exe' } $else { '' })
		// Build only this probe so it can intercept the native Boehm adapters.
		source := os.join_path(recovery_fixture_dir, 'checked_zero.c.v')
		compiler := recovery_compiler()
		for mode in ['boehm_full', 'boehm_full_opt'] {
			build := os.exec([...compiler, '-o', bin, '-gc', mode, source])
			assert build.exit_code == 0, '${mode}: ${build.output}'
			result := os.exec([bin])
			assert result.exit_code == 0, '${mode}: ${result.output}'
		}
	}
}
