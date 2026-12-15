module main

import os
import rand
import semver

fn test_parse_git_version() {
	if _ := parse_git_version('abcd') {
		assert false
	}
	assert parse_git_version('git version 2.44.0.windows.1')! == '2.44.0'
	assert parse_git_version('git version 2.34.0')! == '2.34.0'
	assert parse_git_version('git version 2.39.3 (Apple Git-146)')! == '2.39.3'
	assert parse_git_version('git version 2.51.1.dirty')! == '2.51.1'
}

fn test_clone_args() {
	url := 'https://example.com/mod.git'
	path := '/tmp/mod'
	head_args := VCS.git.clone_args(url, '', path)!
	tag_args := VCS.git.clone_args(url, 'v0.1.0', path)!
	assert tag_args.len == head_args.len + 2
	assert tag_args.contains('--branch=v0.1.0')
	assert tag_args.filter(it == '--branch=v0.1.0').len == 1
	branch := tag_args[tag_args.index('--branch=v0.1.0')]
	assert branch == '--branch=v0.1.0'
	assert !branch.contains(url)
	assert !branch.contains(path)
	assert tag_args.contains(url)
	assert tag_args.contains(path)
	payload := r'$(touch /tmp/v-advisory/pwned)'
	payload_args := VCS.git.clone_args(url, payload, path)!
	assert payload_args.len == head_args.len + 2
	assert payload_args.contains('--branch=${payload}')
	assert payload_args.filter(it.contains(payload)).len == 1
	packed := 'v1 --upload-pack=echo'
	packed_args := VCS.git.clone_args(url, packed, path)!
	assert packed_args.len == head_args.len + 2
	assert packed_args.contains('--branch=${packed}')
	assert !packed_args.contains('--upload-pack=echo')
	assert !packed_args.contains(packed)
	if _ := VCS.git.clone_args(url, 'v0.1.0\n', path) {
		assert false
	}
	// A source that looks like an option is never passed on to git.
	if _ := VCS.git.clone_args('--upload-pack=touch pwned', '', path) {
		assert false
	}
	assert head_args.filter(it.starts_with('--branch')).len == 0
	assert !head_args.contains('-b')
	assert !head_args.contains('--single-branch')
}

// save_git_config_env and restore_git_config_env keep these tests from leaking
// GIT_CONFIG_* variables, or the HOME and XDG_CONFIG_HOME config locations, into the
// rest of the test process.
fn save_git_config_env() map[string]string {
	mut saved := map[string]string{}
	for name in ['GIT_CONFIG_COUNT', 'GIT_CONFIG_KEY_0', 'GIT_CONFIG_VALUE_0', 'GIT_CONFIG_KEY_2',
		'GIT_CONFIG_VALUE_2', 'GIT_CONFIG_PARAMETERS', 'GIT_CONFIG_GLOBAL', 'GIT_CONFIG_NOSYSTEM',
		'HOME', 'XDG_CONFIG_HOME'] {
		saved[name] = os.getenv(name)
	}
	return saved
}

fn restore_git_config_env(saved map[string]string) {
	for name, value in saved {
		if value == '' {
			os.unsetenv(name)
		} else {
			os.setenv(name, value, true)
		}
	}
}

// A count that cannot be extended must be left alone: rewriting it would overwrite
// the user's own config entries, or hide them from git. GIT_CONFIG_PARAMETERS is
// separate, so the setting still reaches git through it.
fn test_enable_git_longpaths_leaves_an_invalid_count_alone() {
	saved := save_git_config_env()
	defer {
		restore_git_config_env(saved)
	}
	for invalid in ['-1', 'two', '2 ', '+2', '99999999999999999999', '2147483647'] {
		os.unsetenv('GIT_CONFIG_KEY_0')
		os.unsetenv('GIT_CONFIG_PARAMETERS')
		os.setenv('GIT_CONFIG_COUNT', invalid, true)
		enable_git_longpaths()
		assert os.getenv('GIT_CONFIG_COUNT') == invalid, invalid
		assert os.getenv('GIT_CONFIG_KEY_0') == '', invalid
		assert os.getenv('GIT_CONFIG_PARAMETERS') == "'core.longpaths=true'", invalid
	}
}

fn test_enable_git_longpaths_appends_after_existing_entries() {
	saved := save_git_config_env()
	defer {
		restore_git_config_env(saved)
	}
	os.unsetenv('GIT_CONFIG_KEY_2')
	os.setenv('GIT_CONFIG_COUNT', '2', true)
	os.setenv('GIT_CONFIG_PARAMETERS', "'core.autocrlf=false'", true)
	enable_git_longpaths()
	assert os.getenv('GIT_CONFIG_COUNT') == '3'
	assert os.getenv('GIT_CONFIG_KEY_2') == 'core.longpaths'
	assert os.getenv('GIT_CONFIG_VALUE_2') == 'true'
	assert os.getenv('GIT_CONFIG_PARAMETERS') == "'core.autocrlf=false' 'core.longpaths=true'"
	os.unsetenv('GIT_CONFIG_COUNT')
	os.unsetenv('GIT_CONFIG_KEY_0')
	os.unsetenv('GIT_CONFIG_PARAMETERS')
	enable_git_longpaths()
	assert os.getenv('GIT_CONFIG_COUNT') == '1'
	assert os.getenv('GIT_CONFIG_KEY_0') == 'core.longpaths'
	assert os.getenv('GIT_CONFIG_PARAMETERS') == "'core.longpaths=true'"
}

// Git before 2.31 ignores GIT_CONFIG_COUNT, but every git version reads
// GIT_CONFIG_PARAMETERS. The COUNT entries are dropped after enabling, so only
// GIT_CONFIG_PARAMETERS can carry core.longpaths to git.
fn test_enable_git_longpaths_reaches_git_without_config_count() {
	saved := save_git_config_env()
	defer {
		restore_git_config_env(saved)
	}
	root := os.join_path(os.vtmp_dir(), 'vpm_longpaths_${rand.ulid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	os.setenv('GIT_CONFIG_PARAMETERS', "'core.autocrlf=false'", true)
	enable_git_longpaths()
	os.unsetenv('GIT_CONFIG_COUNT')
	os.unsetenv('GIT_CONFIG_KEY_0')
	os.unsetenv('GIT_CONFIG_VALUE_0')
	// Isolate git from the machine's own config, which may already set core.longpaths.
	// GIT_CONFIG_GLOBAL is only read by git 2.32 and later, so HOME and XDG_CONFIG_HOME
	// also move the user config into the test root for the older git this test is for.
	empty_config := os.join_path(root, 'empty.gitconfig')
	os.write_file(empty_config, '')!
	os.setenv('HOME', root, true)
	os.setenv('XDG_CONFIG_HOME', root, true)
	os.setenv('GIT_CONFIG_NOSYSTEM', '1', true)
	os.setenv('GIT_CONFIG_GLOBAL', empty_config, true)
	res := os.exec(['git', '-C', root, 'config', '--get', 'core.longpaths'])
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == 'true'
}

fn test_git_clone_contains_historical_blobs() {
	root := os.join_path(os.vtmp_dir(), 'vpm_clone_blobs_${rand.ulid()}')
	repo := os.join_path(root, 'source')
	clone := os.join_path(root, 'clone')
	os.mkdir_all(repo)!
	defer {
		os.rmdir_all(root) or {}
	}
	vcs_test_git(repo, ['init'])
	// Use the file transport so Git honors filtering, unlike a plain local-path clone.
	vcs_test_git(repo, ['config', 'uploadpack.allowFilter', 'true'])
	os.write_file(os.join_path(repo, 'module.v'), 'module example\n\nconst value = 1\n')!
	vcs_test_git(repo, ['add', 'module.v'])
	vcs_test_git(repo, ['commit', '-m', 'original module'])
	os.write_file(os.join_path(repo, 'module.v'), 'module example\n\nconst value = 2\n')!
	vcs_test_git(repo, ['commit', '-am', 'updated module'])
	mut normalized_path := repo.replace('\\', '/')
	if !normalized_path.starts_with('/') {
		normalized_path = '/${normalized_path}'
	}
	url := 'file://${normalized_path}'
	VCS.git.clone(url, '', clone)!
	// Checking out HEAD fetches its blobs even in a partial clone. Inspect all history to
	// detect omitted blobs without allowing Git to fetch them lazily during the check.
	objects := vcs_test_git(clone, ['rev-list', '--objects', '--all', '--missing=print'])
	missing := objects.split_into_lines().filter(it.starts_with('?'))
	assert missing.len == 0, 'clone omitted objects: ${missing}'
}

fn vcs_test_git(repo string, args []string) string {
	mut command := ['git', '-C', repo, '-c', 'user.name=VPM test', '-c',
		'user.email=vpm-test@example.com']
	command << args
	result := os.exec(command)
	assert result.exit_code == 0, result.output
	return result.output
}

fn test_git_clone_args_leave_submodules_to_a_command_of_their_own() {
	shallow := git_clone_args(semver.from('2.36.0')!, 'linux')!
	assert shallow.install == ['clone', '-c', 'submodule.active=.', '--depth', '1']
	assert shallow.submodules == ['submodule', 'update', '--require-init', '--recursive',
		'--single-branch', '--depth=1']
	windows := git_clone_args(semver.from('2.51.0')!, 'windows')!
	assert windows.install == shallow.install
	assert windows.submodules == shallow.submodules[..shallow.submodules.len - 1]
	// Older versions of `git submodule update` do not know all of these options.
	old := git_clone_args(semver.from('2.35.9')!, 'linux')!
	assert old.install == ['clone', '--recursive', '--depth', '1']
	assert old.submodules == []
}

fn test_git_clone_gets_submodules_and_records_them_as_active() {
	$if windows {
		// The nested `.git/modules` paths of a submodule clone exceed MAX_PATH
		// under the test directories there.
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vpm_clone_submodules_${rand.ulid()}')
	os.mkdir_all(root)!
	old_protocols := os.getenv('GIT_ALLOW_PROTOCOL')
	// Recent git versions refuse to clone submodules from local paths by default.
	os.setenv('GIT_ALLOW_PROTOCOL', 'file', true)
	defer {
		if old_protocols == '' {
			os.unsetenv('GIT_ALLOW_PROTOCOL')
		} else {
			os.setenv('GIT_ALLOW_PROTOCOL', old_protocols, true)
		}
		os.rmdir_all(root) or {}
	}
	inner := vcs_test_repo(root, 'inner')!
	middle := vcs_test_repo(root, 'middle')!
	vcs_test_git(middle, ['submodule', 'add', '--quiet', inner, 'inner'])
	vcs_test_git(middle, ['commit', '--quiet', '-m', 'add inner'])
	outer := vcs_test_repo(root, 'outer')!
	vcs_test_git(outer, ['submodule', 'add', '--quiet', middle, 'middle'])
	vcs_test_git(outer, ['commit', '--quiet', '-m', 'add middle'])

	plain_clone := os.join_path(root, 'c1')
	VCS.git.clone(inner, '', plain_clone)!
	assert !has_git_submodules(plain_clone)
	assert vcs_test_git(plain_clone, ['config', 'submodule.active']).trim_space() == '.'

	clone := os.join_path(root, 'c2')
	VCS.git.clone(outer, '', clone)!
	assert has_git_submodules(clone)
	assert os.read_file(os.join_path(clone, 'middle', 'inner', 'inner.txt'))! == 'inner'
	assert os.read_file(os.join_path(clone, 'middle', 'middle.txt'))! == 'middle'
	assert vcs_test_git(clone, ['config', 'submodule.active']).trim_space() == '.'
	assert vcs_test_git(clone, ['status', '--porcelain']) == ''

	// A submodule that cannot be cloned fails the clone.
	os.rmdir_all(inner)!
	os.rmdir_all(middle)!
	if _ := VCS.git.clone(outer, '', os.join_path(root, 'c3')) {
		assert false, 'cloned a module without its submodule'
	}
}

fn vcs_test_repo(root string, name string) !string {
	repo := os.join_path(root, name)
	os.mkdir(repo)!
	vcs_test_git(repo, ['init', '--quiet'])
	os.write_file(os.join_path(repo, name + '.txt'), name)!
	vcs_test_git(repo, ['add', '.'])
	vcs_test_git(repo, ['commit', '--quiet', '-m', name])
	return repo.replace('\\', '/')
}

// The revision that the files of a repository record is the one that git reports, and is none
// where git has to look further.
fn test_recorded_git_head_is_the_revision_of_git() {
	root := os.join_path(os.vtmp_dir(), 'vpm_recorded_head_${rand.ulid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	assert recorded_git_head(os.join_path(root, 'missing')) == none
	unborn := os.join_path(root, 'unborn')
	os.mkdir(unborn)!
	vcs_test_git(unborn, ['init', '--quiet'])
	assert recorded_git_head(os.join_path(unborn, '.git')) == none
	assert head_revision(unborn) == ''

	repo := vcs_test_repo(root, 'repo')!
	git_dir := os.join_path(repo, '.git')
	first := vcs_test_git(repo, ['rev-parse', 'HEAD']).trim_space()
	assert first.len == 40
	assert recorded_git_head(git_dir) or { '' } == first
	vcs_test_git(repo, ['checkout', '--quiet', '-b', 'feature/one'])
	vcs_test_git(repo, ['commit', '--quiet', '--allow-empty', '-m', 'second'])
	second := vcs_test_git(repo, ['rev-parse', 'HEAD']).trim_space()
	assert second != first
	assert recorded_git_head(git_dir) or { '' } == second
	// The branches of a fresh clone, or of one that `git gc` ran in, are in one file.
	vcs_test_git(repo, ['branch', 'one'])
	vcs_test_git(repo, ['pack-refs', '--all'])
	assert !os.exists(os.join_path(git_dir, 'refs', 'heads', 'feature', 'one'))
	assert recorded_git_head(git_dir) or { '' } == second
	// A file of a branch is newer than the packed one.
	vcs_test_git(repo, ['reset', '--quiet', '--hard', first])
	assert recorded_git_head(git_dir) or { '' } == first
	vcs_test_git(repo, ['checkout', '--quiet', '--detach', second])
	assert recorded_git_head(git_dir) or { '' } == second
	vcs_test_git(repo, ['tag', '-a', '-m', 'annotated', 'v1.0.0'])
	vcs_test_git(repo, ['checkout', '--quiet', 'v1.0.0'])
	assert recorded_git_head(git_dir) or { '' } == second

	worktree := os.join_path(root, 'worktree')
	vcs_test_git(repo, ['worktree', 'add', '--quiet', '--detach', worktree, first])
	assert recorded_git_head(os.join_path(worktree, '.git')) == none
	assert head_revision(worktree) == first
	assert head_revision(repo) == second

	// Git looks for the repository elsewhere then.
	saved := os.getenv('GIT_DIR')
	os.setenv('GIT_DIR', os.join_path(root, 'elsewhere'), true)
	assert recorded_git_head(git_dir) == none
	if saved == '' {
		os.unsetenv('GIT_DIR')
	} else {
		os.setenv('GIT_DIR', saved, true)
	}
	for head in ['', 'ref: refs/heads/.invalid', 'ref: refs/tags/v1.0.0', 'ref: refs/heads/../../HEAD',
		second[..39], second.to_upper(), 'ref: ' + second] {
		os.write_file(os.join_path(git_dir, 'HEAD'), head + '\n')!
		assert recorded_git_head(git_dir) == none, head
	}
}
