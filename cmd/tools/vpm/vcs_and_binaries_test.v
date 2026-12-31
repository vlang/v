module main

import crypto.sha256
import json2
import net.http
import os
import rand
import semver
import test_utils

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

fn test_git_checkout_preserves_lf_with_autocrlf_true() ! {
	saved := save_git_config_env()
	defer {
		restore_git_config_env(saved)
	}
	root := os.join_path(os.vtmp_dir(), 'vpm_autocrlf_${rand.ulid()}')
	origin := os.join_path(root, 'origin')
	os.mkdir_all(origin)!
	defer {
		os.rmdir_all(root) or {}
	}
	global_cfg := os.join_path(root, '.gitconfig')
	os.write_file(global_cfg, '[core]\n\tautocrlf = true\n')!
	os.unsetenv('GIT_CONFIG_COUNT')
	os.unsetenv('GIT_CONFIG_PARAMETERS')
	os.setenv('HOME', root, true)
	os.setenv('XDG_CONFIG_HOME', root, true)
	os.setenv('GIT_CONFIG_NOSYSTEM', '1', true)
	os.setenv('GIT_CONFIG_GLOBAL', global_cfg, true)
	vcs_test_git(origin, ['init', '--quiet'])
	os.write_file(os.join_path(origin, 'v.mod'), "Module {\n\tname: 'demo'\n\tversion: '0.1.0'\n}\n")!
	os.write_file(os.join_path(origin, 'demo.v'), 'module demo\npub fn value() int {\n\treturn 1\n}\n')!
	vcs_test_git(origin, ['-c', 'core.autocrlf=false', 'add', '.'])
	vcs_test_git(origin, ['commit', '--quiet', '-m', 'first'])
	rev1 := vcs_test_git(origin, ['rev-parse', 'HEAD']).trim_space()
	hash1 := dir_sha256(origin)!
	os.write_file(os.join_path(origin, 'demo.v'), 'module demo\npub fn value() int {\n\treturn 2\n}\n')!
	vcs_test_git(origin, ['-c', 'core.autocrlf=false', 'add', 'demo.v'])
	vcs_test_git(origin, ['commit', '--quiet', '-m', 'second'])
	rev2 := vcs_test_git(origin, ['rev-parse', 'HEAD']).trim_space()
	hash2 := dir_sha256(origin)!
	// Confirm core.autocrlf=true is active and would rewrite LF to CRLF without vpm's override.
	plain_clone := os.join_path(root, 'plain')
	plain_res := os.exec(['git', 'clone', '--quiet', origin, plain_clone])
	assert plain_res.exit_code == 0, plain_res.output
	assert os.read_file(os.join_path(plain_clone, 'demo.v'))!.contains('\r\n')
	locked_clone := os.join_path(root, 'locked')
	mut scope := LockScope{
		dir:     root
		active:  true
		entries: {
			'demo': LockedModule{
				requested: 'demo'
				revision:  rev1
				url:       origin
				hash:      hash1
			}
		}
	}
	clone_module_source(.git, 'demo', origin, '', locked_clone, mut scope)!
	assert !os.read_file(os.join_path(locked_clone, 'demo.v'))!.contains('\r\n')
	assert dir_sha256(locked_clone)! == hash1
	// Subsequent checkout with local core.autocrlf=true must also keep LF bytes.
	vcs_test_git(locked_clone, ['config', 'core.autocrlf', 'true'])
	VCS.git.checkout(locked_clone, rev2)!
	assert !os.read_file(os.join_path(locked_clone, 'demo.v'))!.contains('\r\n')
	assert dir_sha256(locked_clone)! == hash2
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

fn testsuite_begin() {
	// Run the CLI in the child with the environment supplied by the fixture.
	if os.args.len > 1 && parse_vpm_command(os.args[1..]) != '' {
		main()
		exit(0)
	}
}

struct BinaryFixture {}

fn (_ BinaryFixture) handle(request http.Request) http.Response {
	return http.Response{
		body: match request.url {
			'/library.a' { 'native binary\x00payload' }
			'/library-v2.a' { 'updated native binary' }
			else { 'wrong payload' }
		}
	}
}

fn binary_test_vpm_result(executable string, project string, environment map[string]string, args []string) os.Result {
	mut process := os.new_process(executable)
	process.set_environment(environment)
	process.set_work_folder(project)
	process.set_args(args)
	process.set_redirect_stdio()
	process.run()
	output := process.stdout_slurp() + process.stderr_slurp()
	process.wait()
	code := process.code
	process.close()
	return os.Result{ exit_code: code, output: output }
}

fn binary_test_run_vpm(executable string, project string, environment map[string]string, args []string) string {
	result := binary_test_vpm_result(executable, project, environment, args)
	assert result.exit_code == 0, result.output
	return result.output
}

fn binary_test_git(root string, args []string) string {
	result := os.exec(['git', '-C', root, '-c', 'user.name=VPM test', '-c',
		'user.email=vpm@example.invalid', ...args])
	assert result.exit_code == 0, result.output
	return result.output.trim_space()
}

fn binary_test_commit(root string, message string) string {
	binary_test_git(root, ['add', '.'])
	binary_test_git(root, ['commit', '--quiet', '-m', message])
	return binary_test_git(root, ['rev-parse', 'HEAD'])
}

fn binary_test_manifest(address string, target string, sha string) string {
	return '{"version":1,"targets":' + json2.encode({
		target: [BinaryFile{
			path:   'lib/libexample.a'
			url:    address
			sha256: sha
		}]
	}) + '}'
}

fn test_binary_manifest_selects_host_and_rejects_unpinned_or_unsafe_files() {
	sha := sha256.hexhash('native binary\x00payload')
	text := binary_test_manifest('https://example.com/library.a', 'macos-arm64', sha)
	assert binary_files(text, 'macos-arm64')!.len == 1
	assert binary_files(text, 'linux-amd64')!.len == 0
	for path in ['', '/absolute', '../escape', 'a/../../escape', 'a//b', 'a/./b', 'a\\b', 'C:/file',
		'installed.json'] {
		bad := text.replace('lib/libexample.a', path.replace('\\', '\\\\'))
		if _ := binary_files(bad, 'macos-arm64') {
			assert false, 'accepted path ${path}'
		}
	}
	for bad in [text.replace(sha, ''), text.replace(sha, 'a'.repeat(63) + 'z'),
		text.replace('"version":1', '"version":2'),
		text.replace('https://example.com', 'http://example.com'),
		text.replace('https://example.com', 'https://user:secret@example.com')] {
		if _ := binary_files(bad, 'macos-arm64') {
			assert false, 'accepted invalid binary manifest'
		}
	}
	assert binary_url_valid('http://127.0.0.1:8000/library.a')
	assert !binary_url_valid('file:///tmp/library.a')
	assert !binary_url_valid('https:///no-host')
	assert !binary_url_valid('https://example.com/library.a#fragment')
	for path in ['a/.. /escape', 'con', 'NUL.a', 'COM1.dll', 'Lpt9', 'a\x00b', 'file.', 'file ',
		'installed.JSON'] {
		assert !binary_relative_path(path) || path.to_lower() == 'installed.json', path
	}
	if _ := binary_redirect(&http.Request{ url: 'https://example.com/library.a' }, 1,
		'http://127.0.0.1/library.a') {
		assert false, 'accepted HTTPS downgrade'
	}
}

fn test_binary_download_is_checked_cached_and_published_only_after_success() ! {
	root := os.join_path(os.temp_dir(), 'vpm-binary-' + rand.ulid())
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut server := test_utils.start_mock_http_server(BinaryFixture{})!
	sha := sha256.hexhash('native binary\x00payload')
	manifest := binary_test_manifest('${server.base_url}/library.a', binary_host_target(), sha)
	os.write_file(os.join_path(root, binary_manifest_name), manifest)!
	before := dir_sha256(root)!
	prepare_binary_artifacts(root, binary_host_target())!
	library := os.join_path(root, binary_directory, 'lib', 'libexample.a')
	assert os.read_file(library)! == 'native binary\x00payload'
	assert dir_sha256(root)! == before
	server.close()
	// An offline repeated preparation must verify and reuse the existing bytes.
	prepare_binary_artifacts(root, binary_host_target())!
	// A failed replacement cannot clobber the last verified installation.
	mut wrong := test_utils.start_mock_http_server(BinaryFixture{})!
	defer { wrong.close() }
	os.write_file(os.join_path(root, binary_manifest_name), binary_test_manifest('${wrong.base_url}/wrong', binary_host_target(), sha))!
	if _ := prepare_binary_artifacts(root, binary_host_target()) {
		assert false, 'accepted wrong checksum'
	}
	assert os.read_file(library)! == 'native binary\x00payload'
	assert dir_sha256(root)! != before
	// Corruption is detected rather than blessed by the existing receipt.
	os.write_file(library, 'corrupt')!
	assert !binary_file_matches(os.join_path(root, binary_directory), BinaryFile{ path: 'lib/libexample.a', sha256: sha })
}

fn test_binary_install_refuses_symlink_destinations() ! {
	$if windows {
		return
	}
	root := os.join_path(os.temp_dir(), 'vpm-binary-link-' + rand.ulid())
	os.mkdir_all(os.join_path(root, 'outside'))!
	os.mkdir_all(os.join_path(root, 'module'))!
	defer { os.rmdir_all(root) or {} }
	module_path := os.join_path(root, 'module')
	os.symlink(os.join_path(root, 'outside'), os.join_path(module_path, binary_directory))!
	os.write_file(os.join_path(module_path, binary_manifest_name), binary_test_manifest('https://example.com/library.a', binary_host_target(), 'a'.repeat(64)))!
	if _ := prepare_binary_artifacts(module_path, binary_host_target()) {
		assert false, 'followed binary symlink'
	}
	assert os.ls(os.join_path(root, 'outside'))!.len == 0
}

fn test_cached_binary_copies_never_follow_cloned_destination_symlinks() ! {
	$if windows {
		return
	}
	root := os.join_path(os.temp_dir(), 'vpm-binary-cache-links-' + rand.ulid())
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut server := test_utils.start_mock_http_server(BinaryFixture{})!
	defer { server.close() }
	installed := os.join_path(root, 'installed')
	os.mkdir(installed)!
	text := binary_test_manifest('${server.base_url}/library.a', binary_host_target(), sha256.hexhash('native binary\x00payload'))
	os.write_file(os.join_path(installed, binary_manifest_name), text)!
	prepare_binary_artifacts(installed, binary_host_target())!
	for nested in [false, true] {
		origin := os.join_path(root, 'origin-${nested}')
		outside := os.join_path(root, 'outside-${nested}')
		os.mkdir(origin)!
		os.mkdir(outside)!
		os.write_file(os.join_path(origin, binary_manifest_name), text)!
		link := os.join_path(origin, binary_directory)
		if nested {
			os.mkdir(link)!
			os.symlink(outside, os.join_path(link, 'lib'))!
		} else {
			os.symlink(outside, link)!
		}
		binary_test_git(origin, ['init', '--quiet'])
		binary_test_commit(origin, 'symlink fixture')
		clone := os.join_path(root, 'clone-${nested}')
		binary_test_git(root, ['clone', '--quiet', origin, clone])
		m := Module{ tmp_path: clone, install_path: installed }
		if nested {
			m.prepare_binaries()!
			assert os.read_file(os.join_path(clone, binary_directory, 'lib/libexample.a'))! == 'native binary\x00payload'
		} else if _ := m.prepare_binaries() {
			assert false, 'accepted a symlink at the managed directory'
		}
		assert os.ls(outside)!.len == 0, 'cached copy wrote outside the cloned module'
	}
}

fn test_cached_binary_copies_include_only_declared_files() ! {
	$if windows {
		return
	}
	root := os.join_path(os.temp_dir(), 'vpm-binary-cache-files-' + rand.ulid())
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut server := test_utils.start_mock_http_server(BinaryFixture{})!
	defer { server.close() }
	installed := os.join_path(root, 'installed')
	clone := os.join_path(root, 'clone')
	os.mkdir(installed)!
	os.mkdir(clone)!
	text := binary_test_manifest('${server.base_url}/library.a', binary_host_target(), sha256.hexhash('native binary\x00payload'))
	for directory in [installed, clone] {
		os.write_file(os.join_path(directory, binary_manifest_name), text)!
	}
	prepare_binary_artifacts(installed, binary_host_target())!
	outside := os.join_path(root, 'outside')
	os.mkdir(outside)!
	os.write_file(os.join_path(outside, 'private'), 'must not be copied')!
	os.symlink(outside, os.join_path(installed, binary_directory, 'unlisted'))!
	m := Module{ tmp_path: clone, install_path: installed }
	m.prepare_binaries()!
	assert !os.exists(os.join_path(clone, binary_directory, 'unlisted'))
	assert os.read_file(os.join_path(clone, binary_directory, 'lib/libexample.a'))! == 'native binary\x00payload'
}

fn test_binary_preparation_removes_assets_for_an_empty_selection_or_missing_manifest() ! {
	root := os.join_path(os.temp_dir(), 'vpm-binary-empty-' + rand.ulid())
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	for manifest in ['', '{"version":1,"targets":{}}'] {
		managed := os.join_path(root, binary_directory)
		os.mkdir(managed)!
		os.write_file(os.join_path(managed, 'old.a'), 'old binary')!
		path := os.join_path(root, binary_manifest_name)
		if manifest != '' { os.write_file(path, manifest)! }
		prepare_binary_artifacts(root, binary_host_target())!
		assert !os.exists(managed)
		if manifest != '' { os.rm(path)! }
	}
}

fn test_vpm_install_fetches_binary_assets_and_keeps_locked_source_hash_stable() ! {
	root := os.join_path(os.temp_dir(), 'vpm-binary-install-' + rand.ulid())
	module_path := os.join_path(root, 'origin')
	os.mkdir_all(module_path)!
	defer { os.rmdir_all(root) or {} }
	mut server := test_utils.start_mock_http_server(BinaryFixture{})!
	mut server_closed := false
	defer { if !server_closed { server.close() } }
	os.write_file(os.join_path(module_path, 'v.mod'), "Module { name: 'binary_demo' version: '1.0.0' }")!
	os.write_file(os.join_path(module_path, 'demo.v'), 'module binary_demo\npub fn value() int { return 42 }\n')!
	// Git for Windows defaults to core.autocrlf=true, which would check the installed
	// clone out with CRLF and change its source hash; keep the bytes as committed.
	os.write_file(os.join_path(module_path, '.gitattributes'), '* -text\n')!
	binary_test_git(module_path, ['init', '--quiet'])
	source_without_assets := binary_test_commit(module_path, 'without assets')
	hash_without_assets := dir_sha256(module_path)!
	executable := os.executable()
	project := os.join_path(root, 'project')
	os.mkdir_all(project)!
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'client' dependencies: ['${module_path.replace('\\', '/')}'] }")!
	mut environment := os.environ()
	environment['VMODULES'] = os.join_path(root, 'modules')
	environment['VTMP'] = os.join_path(root, 'tmp')
	environment['VEXE'] = @VEXE
	environment['VPM_NO_INCREMENT'] = '1'
	environment['VPM_FAIL_ON_PROMPT'] = '1'
	binary_test_run_vpm(executable, project, environment, ['install'])
	installed := os.join_path(root, 'modules', 'binary_demo')
	lock_without_assets := os.read_file(os.join_path(project, lockfile_name))!
	os.write_file(os.join_path(module_path, binary_manifest_name), binary_test_manifest('${server.base_url}/library.a', binary_host_target(), sha256.hexhash('native binary\x00payload')))!
	source_with_assets := binary_test_commit(module_path, 'with assets')
	binary_test_run_vpm(executable, project, environment, ['update', 'binary_demo'])
	assert os.read_file(os.join_path(installed, binary_directory, 'lib', 'libexample.a'))! == 'native binary\x00payload'
	assert dir_sha256(installed)! == dir_sha256(module_path)!
	assert local_git_changes_reason(installed) == ''
	// Reinstall repairs a missing binary even when the source revision is current.
	os.rm(os.join_path(installed, binary_directory, 'lib', 'libexample.a'))!
	binary_test_run_vpm(executable, project, environment, ['install', '--locked'])
	assert os.read_file(os.join_path(installed, binary_directory, 'lib', 'libexample.a'))! == 'native binary\x00payload'
	// A checksum failure must restore the source, assets, branch/detached state
	// and lockfile, rather than leaving incompatible bindings and library bytes.
	lock_with_assets := os.read_file(os.join_path(project, lockfile_name))!
	receipt_with_assets := os.read_file(os.join_path(installed, binary_directory, 'installed.json'))!
	branch := binary_test_git(installed, ['symbolic-ref', '--short', 'HEAD'])
	os.write_file(os.join_path(module_path, 'demo.v'), 'module binary_demo\npub fn value() int { return 43 }\n')!
	os.write_file(os.join_path(module_path, binary_manifest_name), binary_test_manifest('${server.base_url}/library-v2.a', binary_host_target(), 'a'.repeat(64)))!
	binary_test_commit(module_path, 'incorrect asset checksum')
	for detached in [false, true] {
		if detached {
			binary_test_git(installed, ['checkout', '--detach', '--quiet', source_with_assets])
		}
		failed := binary_test_vpm_result(executable, project, environment, ['update', 'binary_demo'])
		assert failed.exit_code != 0, failed.output
		assert failed.output.contains('binary checksum mismatch'), failed.output
		assert binary_test_git(installed, ['rev-parse', 'HEAD']) == source_with_assets
		assert os.read_file(os.join_path(installed, 'demo.v'))!.contains('return 42')
		assert os.read_file(os.join_path(installed, binary_directory, 'lib/libexample.a'))! == 'native binary\x00payload'
		assert os.read_file(os.join_path(installed, binary_directory, 'installed.json'))! == receipt_with_assets
		assert os.read_file(os.join_path(project, lockfile_name))! == lock_with_assets
		current_branch := os.exec(['git', '-C', installed, 'symbolic-ref', '--quiet', '--short',
			'HEAD'])
		if detached {
			assert current_branch.exit_code != 0
		} else {
			assert current_branch.output.trim_space() == branch
		}
	}
	binary_test_git(installed, ['checkout', '--quiet', branch])
	// Updating the source revision must also replace its associated native assets.
	os.write_file(os.join_path(module_path, binary_manifest_name), binary_test_manifest('${server.base_url}/library-v2.a', binary_host_target(), sha256.hexhash('updated native binary')))!
	source_updated_assets := binary_test_commit(module_path, 'updated binary')
	binary_test_run_vpm(executable, project, environment, ['update', 'binary_demo'])
	assert os.read_file(os.join_path(installed, binary_directory, 'lib', 'libexample.a'))! == 'updated native binary'
	updated_lock := os.read_file(os.join_path(project, lockfile_name))!
	// Removing this host's target retires its managed payload.
	os.write_file(os.join_path(module_path, binary_manifest_name), '{"version":1,"targets":{}}')!
	binary_test_commit(module_path, 'remove host target')
	binary_test_run_vpm(executable, project, environment, ['update', 'binary_demo'])
	assert !os.exists(os.join_path(installed, binary_directory))
	assert dir_sha256(installed)! == dir_sha256(module_path)!
	// Restore an asset-bearing revision, then restore the older source-only
	// revision. Both must have exactly the managed inputs of a clean install.
	os.write_file(os.join_path(project, lockfile_name), updated_lock)!
	binary_test_run_vpm(executable, project, environment, ['install', '--locked'])
	assert binary_test_git(installed, ['rev-parse', 'HEAD']) == source_updated_assets
	assert os.read_file(os.join_path(installed, binary_directory, 'lib/libexample.a'))! == 'updated native binary'
	server.close()
	server_closed = true
	lock_before := os.read_file(os.join_path(project, lockfile_name))!
	binary_test_run_vpm(executable, project, environment, ['install', '--locked'])
	assert os.read_file(os.join_path(project, lockfile_name))! == lock_before
	os.write_file(os.join_path(project, lockfile_name), lock_without_assets)!
	binary_test_run_vpm(executable, project, environment, ['install', '--locked'])
	assert binary_test_git(installed, ['rev-parse', 'HEAD']) == source_without_assets
	assert !os.exists(os.join_path(installed, binary_directory))
	assert dir_sha256(installed)! == hash_without_assets
	assert os.read_file(os.join_path(project, lockfile_name))! == lock_without_assets
}
