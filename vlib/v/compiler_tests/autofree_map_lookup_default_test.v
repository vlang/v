// vtest ownership
import os

fn test_map_struct_lookup_defaults_do_not_leak() {
	root := os.join_path(os.vtmp_dir(), 'map_lookup_default_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.cp(os.join_path(@VMODROOT, 'vlib/v/compiler_tests/testdata/map_lookup_default.vv'),
		source)!
	for flags in [[]string{}, ['-autofree']] {
		for mode in [['-no-parallel'], []string{}] {
			out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache',
				'-gc', 'none', '-d', 'track_heap', ...flags, ...mode, '-o',
				os.join_path(root, 'program'), 'run', source])
			assert out.exit_code == 0, '${flags} ${mode}: ${out.output}'
			assert out.output.trim_space() == 'ok', out.output
		}
	}
}
