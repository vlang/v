// vtest ownership
import os

fn test_map_struct_lookup_defaults_do_not_leak() {
	check_lookup('map_lookup_default', [[]string{}, ['-autofree']])!
}

fn test_map_pointer_lookup_only_drops_missing_entries() {
	check_lookup('map_pointer_fallback', [['-autofree']])!
}

fn check_lookup(fixture string, modes [][]string) ! {
	root := os.join_path(os.vtmp_dir(), '${fixture}_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.cp(os.join_path(@VMODROOT, 'vlib/v/compiler_tests/testdata/${fixture}.vv'),
		source)!
	for flags in modes {
		for mode in [['-no-parallel'], []string{}] {
			out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-gc',
				'none', '-d', 'track_heap', ...flags, ...mode, '-o', os.join_path(root, 'program'),
				'run', source])
			assert out.exit_code == 0, '${flags} ${mode}: ${out.output}'
			assert out.output.trim_space() == 'ok', out.output
		}
	}
}
