module main

import os

fn commit_files(subject string, files []string) ! {
	for path in files {
		os.mkdir_all(os.dir(path))!
		os.write_file(path, subject + '\n')!
	}
	run_checked(['git', 'add', '--all'])!
	run_checked(['git', 'commit', '--quiet', '--no-gpg-sign', '--allow-empty', '-m', subject])!
}

fn run_checked(args []string) ! {
	result := os.exec(args)
	if result.exit_code != 0 {
		return error('${args}: ${result.output}')
	}
}

fn test_changelog_filters_maintenance_commits() ! {
	temp_dir := os.join_path(os.vtmp_dir(), 'changelog_helper_${os.getpid()}')
	os.mkdir(temp_dir)!
	defer {
		os.rmdir_all(temp_dir) or {}
	}
	binary := os.join_path(temp_dir, 'changelog_helper' + if os.user_os() == 'windows' {
		'.exe'
	} else {
		''
	})
	helper := os.join_path(os.dir(os.dir(@FILE)), 'changelog_helper.v')
	run_checked([@VEXE, '-o', binary, helper])!

	repo := os.join_path(temp_dir, 'repo')
	os.mkdir(repo)!
	original_dir := os.getwd()
	os.chdir(repo)!
	defer {
		os.chdir(original_dir) or {}
	}

	run_checked(['git', 'init', '--quiet'])!
	run_checked(['git', 'config', 'user.name', 'Changelog Fixture'])!
	run_checked(['git', 'config', 'user.email', 'changelog@example.invalid'])!
	commit_files('cgen: before the release', ['vlib/v/gen/c/old.v'])!
	run_checked(['git', 'tag', '0.5.2'])!
	commit_files('V 0.5.2', [])!
	commit_files('checker: cover a regression', ['vlib/v/tests/regression.vv'])!
	commit_files('tests: share checker fixture builds', ['vlib/v/test_passes.txt',
		'vlib/v/checker/return_test.v'])!
	commit_files('parser: test platform diagnostics', ['vlib/v/parser/diagnostics_test_linux.c.v'])!
	commit_files('ci: rebalance a test shard', ['.github/workflows/tests.yml'])!
	commit_files('docs: refresh examples', ['README.md'])!
	commit_files('builtin: run vfmt on arrays', ['vlib/builtin/array.v'])!
	commit_files('checker: fix return types with new tests', [
		'vlib/v/checker/checker.v',
		'vlib/v/tests/return_test.v',
	])!
	commit_files('tests: fix vtest argument forwarding', ['cmd/tools/vtest.v', 'cmd/tools/vtest_test.v'])!
	commit_files('\u200bRetain quoted diagnostics', ['vlib/v/parser/space in path.v'])!
	commit_files('Retain quoted diagnostics', ['vlib/v/parser/second.v'])!
	commit_files('net.http: keep test requests connected across a timeout without dropping the response header in flight',
		['vlib/net/http/http.v'])!

	old_changelog := '## V 0.5.2\n\n- Previous release.\n'
	input := '## V 0.6.0 TODO\n\n' + old_changelog
	os.write_file('CHANGELOG.md', input)!
	os.write_file('log.txt', 'stale temporary data\n')!
	run_checked([binary, '0.6.0'])!
	changelog := os.read_file('CHANGELOG.md')!
	assert changelog.starts_with('## V 0.6.0\n\n')
	assert changelog.ends_with(old_changelog)
	assert !changelog.contains('TODO')
	assert !changelog.contains('before the release')
	assert !changelog.contains('cover a regression')
	assert !changelog.contains('share checker fixture builds')
	assert !changelog.contains('test platform diagnostics')
	assert !changelog.contains('rebalance a test shard')
	assert !changelog.contains('refresh examples')
	assert !changelog.contains('run vfmt')
	assert changelog.contains('#### Checker improvements/fixes\n\n- checker: fix return types with new tests')
	assert changelog.contains('#### Tools\n\n- tests: fix vtest argument forwarding')
	assert changelog.contains('#### Parser improvements\n\n- Retain quoted diagnostics')
	assert changelog.count('Retain quoted diagnostics') == 1
	assert !changelog.contains('\u200b')
	assert changelog.split_into_lines().all(it.len <= 100)
	assert os.read_file('log.txt')! == 'stale temporary data\n'

	assert os.exec([binary, '0.6.0']).exit_code != 0
	assert os.read_file('CHANGELOG.md')! == changelog
	os.write_file('CHANGELOG.md', input)!
	run_checked(['git', 'tag', '-d', '0.5.2'])!
	assert os.exec([binary, '0.6.0']).exit_code != 0
	assert os.read_file('CHANGELOG.md')! == input
}
