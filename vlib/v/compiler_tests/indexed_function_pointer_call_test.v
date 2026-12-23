import os

fn test_indexed_function_pointer_calls_in_debug_and_optimized_builds() ! {
	work := os.join_path(os.vtmp_dir(), 'indexed_calls_${os.getpid()}')
	os.mkdir_all(work)!
	defer { os.rmdir_all(work) or {} }
	source := os.join_path(@VEXEROOT, 'vlib', 'v', 'tests', 'fns', 'indexed_function_pointer_call_test.v')
	modes := ['debug', 'prod']
	suffix := $if windows { '.exe' } $else { '' }
	programs := modes.map(os.join_path(work, it) + suffix)
	mut jobs := []thread os.Result{}
	for i, mode in modes {
		mut command := [@VEXE, '-no-retry-compilation', '-gc', 'none', '-cc', 'clang', '-skip-running']
		if mode == 'prod' { command << '-prod' }
		command << ['-o', programs[i], source]
		jobs << spawn os.exec(command)
	}
	for i, build in jobs.wait() {
		assert build.exit_code == 0, '${modes[i]}: ${build.output}'
		result := os.exec([programs[i]])
		assert result.exit_code == 0, '${modes[i]}: ${result.output}'
	}
}
