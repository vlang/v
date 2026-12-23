// vtest ownership
import arrays.parallel
import os
import v.cmdexec

// A local moved on only some paths (in one branch, or in a loop) must still be freed
// exactly once on every path (issue #33765).
fn test_autofree_frees_values_moved_on_some_paths() {
	root := os.join_path(os.vtmp_dir(), 'autofree_conditional_move_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.c.v')
	os.cp(os.join_path(@VMODROOT, 'vlib/v/compiler_tests/testdata/autofree_conditional_move.vv'),
		source)!
	modes := [['-no-parallel'], []string{}]
	results := parallel.amap(modes, fn [root, source] (mode []string) os.Result {
		name := if mode.len == 0 { 'parallel' } else { 'serial' }
		return cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-autofree', '-gc', 'none', '-d',
			'track_heap', ...mode, '-o', os.join_path(root, name), 'run', source],
			'', {
				'VFLAGS':               ''
				'VTOOLS_CACHE_VERBOSE': ''
			})
	}, workers: 2)
	for i, out in results {
		mode := modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space() == 'ok', out.output
	}
}
