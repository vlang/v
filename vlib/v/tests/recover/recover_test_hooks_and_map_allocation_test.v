import os
import v.cmdexec

const vexe = os.getenv('VEXE')

// A failed assert in a helper of `after_each` jumps out of the hook, past its
// deferred blocks. The panic frames that they linked must not outlive the hook,
// or the panic of the next test unwinds into the abandoned stack of the hook.
const hook_test_source = "fn check() {
	assert false, 'after_each fails'
}

fn after_each() {
	defer {
		println('after_each cleanup')
	}
	check()
}

fn test_first() {
	defer {
		recover()
	}
	println('first')
}

fn cleanup_then_panic() {
	defer {
		println('cleanup')
	}
	panic('boom')
}

fn test_second() {
	cleanup_then_panic()
}
"

fn test_failed_assert_in_after_each_leaves_no_panic_frames() {
	dir := os.join_path(os.vtmp_dir(), 'recover_after_each_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	src := os.join_path(dir, 'hook_test.v')
	os.write_file(src, hook_test_source)!
	exe := os.join_path(dir, 'hook_test')
	job := os.getenv('GITHUB_JOB')
	msan := $if linux { job == 'sanitize-memory-clang' } $else { false }
	// The Linux MemorySanitizer shard can cache the fixture with the default C backend.
	mut build_flags := if msan { ['-skip-running'] } else { ['-b', 'c', '-skip-running'] }
	$if linux {
		// This fixture checks the panic message and deferred cleanup.
		build_flags << ['-d', 'no_backtrace']
		asan := job == 'sanitize-address-clang-without-gc'
		if msan || asan {
			build_flags << ['-gc', 'none']
		}
		asan_glibc := $if glibc ? { asan } $else { false }
		if msan || asan_glibc {
			// Keep the inferred define order to share the module cache.
			build_flags << '-glibc'
		}
	}
	// Build both fixture tests for the explicit run below.
	compile := cmdexec.run_in_merged_with_env(vexe, [...build_flags, '-o', exe, src], '', {
		'VTEST_ONLY_FN': ''
	})
	assert compile.exit_code == 0, compile.output
	run := os.exec([exe])
	assert run.exit_code == 1, run.output
	assert run.output.contains('after_each fails'), run.output
	assert 'cleanup' in run.output.split_into_lines(), run.output
	assert run.output.contains('V panic: boom'), run.output
	assert !run.output.contains('after_each cleanup'), run.output
}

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
