// vtest ownership
import os
import v.cmdexec

// `s = f() or { s }`, and the `if` and `match` forms, replace a variable with its own value on
// one path. The old value must not be freed while the variable still uses it.
fn test_a_branch_yielding_the_assigned_variable_keeps_its_storage() {
	root := os.join_path(os.vtmp_dir(), 'branch_yields_target_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.c.v')
	os.cp(os.join_path(@VMODROOT, 'vlib/v/compiler_tests/testdata/branch_yields_target.vv'),
		source)!
	for ownership in [['-autofree', '-d', 'expect_no_leaks=true'], ['-ownership']] {
		for parallel in [['-no-parallel'], []string{}] {
			flags := [...ownership, ...parallel]
			out := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', ...flags, '-gc', 'none',
				'-d', 'track_heap', '-o', os.join_path(root, 'program'), 'run', source], '', {
				'VFLAGS':               ''
				'VTOOLS_CACHE_VERBOSE': ''
			})
			assert out.exit_code == 0, '${flags}: ${out.output}'
			assert out.output.trim_space() == 'ok', '${flags}: ${out.output}'
		}
	}
}
