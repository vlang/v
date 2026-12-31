import os

const tool_dir = os.join_path(os.vtmp_dir(), 'vlto_bench_tool_${os.getpid()}')
const tool = os.join_path(tool_dir, 'vlto_bench' + $if windows { '.exe' } $else { '' })
const work_dir = os.join_path(os.vtmp_dir(), 'vlto_bench_work_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir_all(tool_dir)!
	build := os.exec([@VEXE, '-o', tool, os.join_path(@VEXEROOT, 'cmd', 'tools', 'vlto_bench.v')])
	assert build.exit_code == 0, build.output
}

fn testsuite_end() {
	os.rmdir_all(tool_dir) or {}
	os.rmdir_all(work_dir) or {}
}

fn test_help_lists_the_benchmark_options() {
	res := os.exec([tool, '-h'])
	assert res.exit_code == 0, res.output
	for option in ['-copies', '-pairs', '-cc', '-mode', '-outdir', '-keep'] {
		assert res.output.contains(option), 'help does not mention ${option}'
	}
}

fn test_dry_run_generates_the_expected_workload() {
	res := os.exec([tool, '-dry-run', '-copies', '4', '-mode', 'small', '-outdir', work_dir])
	assert res.exit_code == 0, res.output
	src := os.read_file(os.join_path(work_dir, 'small', 'workload.v'))!
	assert src.contains('@[noinline; ignore_overflow]'), src
	for name in ['mix_0', 'mix_1', 'mix_2', 'mix_3'] {
		assert src.contains('fn ${name}(x u64) u64'), src
		assert src.contains('acc = ${name}(acc)'), src
	}
	assert !src.contains('mix_4'), src
}

fn test_existing_artifact_directory_is_never_reused() {
	existing := os.join_path(tool_dir, 'existing')
	os.mkdir_all(os.join_path(existing, 'small'))!
	sentinel := os.join_path(existing, 'small', 'workload.v')
	os.write_file(sentinel, 'original')!
	for args in [['-dry-run'], ['-copies', '1', '-pairs', '1']] {
		mut command := [tool, '-outdir', existing]
		command << args
		res := os.exec(command)
		assert res.exit_code == 1, res.output
		assert res.output.contains('cannot create new artifact directory'), res.output
		assert os.read_file(sentinel)! == 'original'
	}
}

fn test_invalid_arguments_are_rejected() {
	data := os.exec([tool, '-data-mib', '-1', '-dry-run'])
	assert data.exit_code == 2, data.output
	assert data.output.contains('-data-mib must be between 0 and 512'), data.output
	pairs := os.exec([tool, '-pairs', '0', '-dry-run'])
	assert pairs.exit_code == 2, pairs.output
	assert pairs.output.contains('-pairs must be between 1 and 50'), pairs.output
	cc := os.exec([tool, '-cc', 'tcc', '-dry-run'])
	assert cc.exit_code == 2, cc.output
	assert cc.output.contains('-cc must be gcc or clang'), cc.output
	unknown := os.exec([tool, '-bogus'])
	assert unknown.exit_code == 2, unknown.output
}
