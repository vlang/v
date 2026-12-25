// vtest ownership
import arrays.parallel
import os

fn test_map_struct_lookup_defaults_do_not_leak() {
	check_lookup('map_lookup_default', [[]string{}, ['-autofree', '-d', 'release_copies']])!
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
	mut commands := [][]string{}
	for flags in modes {
		for mode in [['-no-parallel'], []string{}] {
			output := os.join_path(root, 'program_${commands.len}')
			commands << [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-gc',
				'none', '-d', 'track_heap', ...flags, ...mode, '-o', output, 'run', source]
		}
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 4)
	for i, out in results {
		assert out.exit_code == 0, '${commands[i]}: ${out.output}'
		assert out.output.trim_space() == 'ok', '${commands[i]}: ${out.output}'
	}
}
