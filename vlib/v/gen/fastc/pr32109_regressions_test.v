import os
import v.cmdexec

fn test_nested_guard_returns_and_call_result_map_reads_match_c() ! {
	root := os.join_path(os.vtmp_dir(), 'fastc_review_regressions_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	// Compile the original regression sources together through the test-file entry point.
	fixtures := [
		$embed_file('../../tests/options/or_block_nested_multi_guard_return_test.v').to_string(),
		$embed_file('../../tests/options/call_result_map_optional_value_test.v').to_string(),
		$embed_file('../../tests/builtin_maps/call_result_map_lookup_order_test.v').to_string(),
	]
	source := os.join_path(root, 'regressions_test.v')
	os.write_file(source, fixtures.join('\n'))!
	suffix := $if windows { '.exe' } $else { '' }
	for backend in ['c', 'fastc'] {
		program := os.join_path(root, 'program_${backend}${suffix}')
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', backend, '-enable-globals', '-o',
			program, source], '', {
			'VFLAGS':  ''
			'VOSARGS': ''
		})
		assert build.exit_code == 0, '${backend}: ${build.output}'
		// FastC's test-file command builds the executable. Run it for both backends.
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, '${backend}: ${run.output}'
	}
}
