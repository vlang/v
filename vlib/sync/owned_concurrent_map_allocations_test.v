import os

fn test_owned_concurrent_map_releases_container_storage() {
	source := os.join_path(@VMODROOT, 'vlib', 'sync', 'testdata', 'owned_concurrent_map.v')
	for autofree in [false, true] {
		mut args := [@VEXE, '-nocache', '-ownership', '-gc', 'none']
		if autofree {
			args << '-autofree'
		}
		args << ['-d', 'trace_malloc', '-d', 'trace_vcalloc', '-d', 'trace_free', 'run', source]
		result := os.exec(args)
		assert result.exit_code == 0, result.output
		assert result.output.contains('begin maps') && result.output.contains('end maps')
		// Exclude runtime startup and shutdown from the allocation balance.
		trace := result.output.all_after('begin maps').all_before('end maps')
		lines := trace.split_into_lines()
		// With -gc none, vcalloc_noscan also traces the underlying vcalloc call.
		allocs := lines.filter(it.starts_with('_v_malloc')
			|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
		// Empty maps call free(nil) for unallocated metadata. Ignore null pointers.
		frees := lines.filter(it.starts_with('free ptr: ')
			&& it.all_after('free ptr: ').trim_left('0x') !in ['', '(nil)']).len
		assert allocs > 0
		assert frees == allocs, 'autofree=${autofree}: ${allocs} allocations, ${frees} frees'
	}
}
