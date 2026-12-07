import os

$if windows {
	import v.fixturetest
}

fn test_checker_fixture_rejects_forwarded_mut_value_for_pointer_storage() {
	fixture := 'vlib/v/checker/tests/modules/comptime_forwarded_mut_pointer_storage'
	root := os.join_path(os.vtmp_dir(), 'fixture_pointer_storage_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut args := ['-no-retry-compilation', '-nocolor', '-nocache', '-checker-fixture', '-b', 'c',
		'-prod']
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang' || asan_glibc {
			// This host probe uses the Ubuntu shard's glibc.
			args << '-glibc'
		}
	}
	args << ['-o', os.join_path(root, 'invalid'), fixture]
	mut process := os.new_process(@VEXE)
	process.set_work_folder(@VEXEROOT)
	process.set_args(args)
	process.set_redirect_stdio_merged()
	process.run()
	mut output := process.stdout_slurp()
	$if windows {
		output = fixturetest.slash_diagnostic_paths(output)
	}
	process.wait()
	exit_code := process.code
	process.close()
	expected := os.read_file(os.join_path(@VEXEROOT, fixture + '.out'))!
	assert exit_code == 1, output
	assert output == expected, output
}
