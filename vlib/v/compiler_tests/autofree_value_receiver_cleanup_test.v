// vtest ownership
import os
import v.cmdexec

fn test_autofree_releases_value_receivers_after_cloning_calls() {
	root := os.join_path(os.vtmp_dir(), 'autofree_value_receiver_cleanup_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.c.v')
	os.cp(os.join_path(@VMODROOT, 'vlib/v/compiler_tests/testdata/autofree_value_receiver_cleanup.vv'),
		source)!
	for mode in [['-no-parallel'], []string{}] {
		out := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-autofree', '-gc', 'none', '-d',
			'track_heap', ...mode, '-o', os.join_path(root, 'program'), 'run', source],
			'', {
				'VFLAGS':               ''
				'VTOOLS_CACHE_VERBOSE': ''
			})
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space() == 'a\nxxxx\nxxxxx\nok', out.output
	}
}
