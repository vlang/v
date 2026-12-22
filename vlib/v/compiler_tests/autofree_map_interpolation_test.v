import arrays.parallel
import os

fn test_autofree_map_interpolation_does_not_leak() {
	root := os.join_path(os.vtmp_dir(), 'autofree_map_interpolation_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.cp(os.join_path(@VMODROOT, 'vlib/v/compiler_tests/testdata/autofree_map_interpolation.vv'),
		source)!
	modes := [['-no-parallel'], []string{}]
	results := parallel.amap(modes, fn [root, source] (mode []string) os.Result {
		name := if mode.len == 0 { 'parallel' } else { 'serial' }
		return os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'track_heap', ...mode, '-o', os.join_path(root, name), 'run',
			source])
	}, workers: 2)
	for i, out in results {
		mode := modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space() == '3\nprint_3\nok', out.output
	}
}
