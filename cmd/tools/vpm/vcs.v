module main

import os
import semver

// Supported version control system commands.
enum VCS {
	git
	hg
}

struct VCSInfo {
	dir  string @[required]
	args struct {
		install  []string   @[required]
		// submodules is the command that gets the submodules of a fresh clone that has
		// some, for a VCS whose `install` command does not.
		submodules []string @[required]
		version  string     @[required] // flag name; passed as one `--flag=<version>` element.
		path     string     @[required] // flag to specify a path. E.g., used to explicitly work on a path during multithreaded updating.
		// update is a list of whole commands, run in order.
		update   [][]string @[required]
		outdated []string   @[required]
	}
}

const vcs_info = init_vcs_info() or {
	vpm_error(err.msg())
	exit(1)
}

// GitCloneArgs has the options of the two commands that clone a module.
struct GitCloneArgs {
	install    []string // the options that `git clone` takes before the url and path
	submodules []string // the command for the submodules of the clone, if it has some
}

// git_clone_args returns the options to clone a module with the installed git `git_ver` on
// `os_name`. `git clone --recursive` starts `git submodule`, a shell script, for every
// repository: that takes longer than cloning a small module, and most have no submodules.
// So the clone leaves them to a command of their own, which is the one that git starts.
fn git_clone_args(git_ver semver.Version, os_name string) !GitCloneArgs {
	// A tagged install needs one commit, so history is pure cost: measured on a
	// large module it was 167s and 96 MB of `.git` without this, against 32s and
	// 13.6 MB with it, for an identical working tree.
	depth := ['--depth', '1']
	git_shallow_submod_ver := semver.from('2.36.0')!
	if git_ver < git_shallow_submod_ver {
		return GitCloneArgs{
			install: ['clone', '--recursive', ...depth]
		}
	}
	mut submodules := ['submodule', 'update', '--require-init', '--recursive', '--single-branch']
	if os_name != 'windows' {
		// The variation of environment factors on windows is too high;
		// the following options are known to work well on != windows,
		// but can sometimes cause failures on windows for yet unknown reasons,
		// see https://discord.com/channels/592103645835821068/665558664949530644/1345422482974310440
		// for more details, about why this is now allowed only on != windows platforms.
		// Keep module blobs in the initial pack. Partial clones need another network
		// fetch during checkout, which can stall installations such as `v install ui2`.
		submodules << '--depth=1'
	}
	return GitCloneArgs{
		// `--recursive` records in the clone that all of its submodules are active, also
		// those that a later update brings.
		install:    ['clone', '-c', 'submodule.active=.', ...depth]
		submodules: submodules
	}
}

fn init_vcs_info() !map[VCS]VCSInfo {
	git_installed_raw_ver := parse_git_version(os.exec_opt(['git', '--version'])!.output) or { '' }
	git_installed_ver := semver.from(git_installed_raw_ver)!
	git_args := git_clone_args(git_installed_ver, os.user_os())!
	return {
		VCS.git: VCSInfo{
			dir:  '.git'
			args: struct {
				install:  git_args.install
				submodules: git_args.submodules
				version:  '--branch'
				// Pull the configured upstream without discarding local history.
				// Detached checkouts use an explicit fetch/checkout in update_module.
				update:   [['pull', '--ff-only', '--recurse-submodules']]
				path:     '-C'
				outdated: ['fetch', 'rev-list -1 HEAD..@{u}']
			}
		}
		VCS.hg:  VCSInfo{
			dir:  '.hg'
			args: struct {
				install:  ['clone']
				submodules: []string{}
				version:  '--rev'
				update:   [['pull', '--update']]
				path:     '-R'
				outdated: ['incoming']
			}
		}
	}
}

// git_config_count returns how many GIT_CONFIG_* entries the environment already
// holds, or none when GIT_CONFIG_COUNT is set to anything but a plain decimal count.
fn git_config_count() ?int {
	text := os.getenv('GIT_CONFIG_COUNT')
	if text == '' {
		return 0
	}
	count := text.int()
	if count < 0 || count == 2147483647 || count.str() != text {
		return none
	}
	return count
}

// enable_git_longpaths sets core.longpaths for every git process vpm starts after
// main begins. The `git --version` call that initializes vcs_info runs before that, and
// reads no config, so it does not need the setting.
// Windows git keeps the 260-character path limit unless that setting is on, and
// vpm's module cache is deep enough to exceed it. The setting goes in two variables:
// GIT_CONFIG_COUNT, which git 2.31 and later read, and GIT_CONFIG_PARAMETERS, the
// variable `git -c` fills in, which every git version reads, so it also covers git
// before 2.31. Existing entries in both are kept, and the new setting is appended
// after them. A GIT_CONFIG_COUNT that is not a plain non-negative decimal is left
// alone and reported, since extending it would overwrite or hide the user's entries.
// The new entries come last, so a core.longpaths=false the user already set is
// overridden for the git processes vpm starts.
fn enable_git_longpaths() {
	mut params := os.getenv('GIT_CONFIG_PARAMETERS')
	if params != '' {
		params += ' '
	}
	os.setenv('GIT_CONFIG_PARAMETERS', "${params}'core.longpaths=true'", true)
	count := git_config_count() or {
		vpm_warn('not adding core.longpaths to GIT_CONFIG_COUNT.',
			details: 'GIT_CONFIG_COUNT is not a plain non-negative integer, so vpm leaves it alone. Git may exit with an error on it.'
		)
		return
	}
	os.setenv('GIT_CONFIG_KEY_${count}', 'core.longpaths', true)
	os.setenv('GIT_CONFIG_VALUE_${count}', 'true', true)
	os.setenv('GIT_CONFIG_COUNT', '${count + 1}', true)
}

fn (vcs VCS) clone_args(url string, version string, path string) ![]string {
	if version.contains('\0') || version.contains('\r') || version.contains('\n') {
		return error('version contains NUL, CR, or LF')
	}
	// A source like `--upload-pack=...` would be taken for an option, not a url.
	if url.starts_with('-') {
		return error('refusing to clone from `${url}`, which looks like an option')
	}
	info := vcs_info[vcs]
	mut args := [vcs.str()]
	args << info.args.install
	if version != '' {
		if vcs == .git {
			args << '--single-branch'
		}
		args << '${info.args.version}=${version}'
	}
	args << [url, path]
	return args
}

fn (vcs VCS) clone(url string, version string, path string) ! {
	args := vcs.clone_args(url, version, path)!
	vpm_log(@FILE_LINE, @FN, 'cmd: ${args}')
	res := os.exec(args)
	if res.exit_code != 0 {
		return error(res.output)
	}
	vpm_log(@FILE_LINE, @FN, 'cmd output: ${res.output}')
	submodules := vcs_info[vcs].args.submodules
	if submodules.len > 0 && has_git_submodules(path) {
		submodule_args := [vcs.str(), '-C', path, ...submodules]
		vpm_log(@FILE_LINE, @FN, 'cmd: ${submodule_args}')
		submodule_res := os.exec(submodule_args)
		if submodule_res.exit_code != 0 {
			return error(submodule_res.output)
		}
	}
}

fn (vcs &VCS) is_executable() ! {
	cmd := vcs.str()
	os.find_abs_path_of_executable(cmd) or {
		return error('VPM requires that `${cmd}` is executable.')
	}
}

fn vcs_used_in_dir(dir string) ?VCS {
	for vcs, info in vcs_info {
		vcs_path := os.real_path(os.join_path(dir, info.dir))
		if os.is_dir(vcs_path) || (vcs == .git && os.is_file(vcs_path)) {
			return vcs
		}
	}
	return none
}

fn vcs_from_str(str string) ?VCS {
	return match str {
		'git' { .git }
		'hg' { .hg }
		else { none }
	}
}

// head_revision returns the full SHA of the current HEAD of the git checkout
// in `dir`, trimmed, or '' when it cannot be determined, e.g. when `dir` is
// not a checkout at all. `hg` checkouts are reported as ''.
fn head_revision(dir string) string {
	head_vcs := vcs_used_in_dir(dir) or { return '' }
	if head_vcs != .git {
		return ''
	}
	if revision := recorded_git_head(os.join_path_single(dir, '.git')) {
		return revision
	}
	res := os.exec_opt(['git', '-C', dir, 'rev-parse', 'HEAD']) or { return '' }
	if res.exit_code != 0 {
		return ''
	}
	return res.output.trim_space()
}

// recorded_git_head returns the commit that HEAD is at in the git repository folder `git_dir`,
// as it is recorded in the files there. An install needs the revisions of its checkouts again
// and again, and starting `git` for each takes far longer. It returns none when the files do
// not plainly tell (a worktree or submodule with its `.git` file, a branch without commits,
// refs that are not kept as files), or when the environment tells git to look elsewhere.
fn recorded_git_head(git_dir string) ?string {
	for name in ['GIT_DIR', 'GIT_COMMON_DIR', 'GIT_NAMESPACE'] {
		if os.getenv(name) != '' {
			return none
		}
	}
	if !os.is_dir(git_dir) || os.exists(os.join_path_single(git_dir, 'commondir')) {
		return none
	}
	head := os.read_file(os.join_path_single(git_dir, 'HEAD')) or { return none }.trim_space()
	if is_git_object_id(head) {
		return head
	}
	ref := head.trim_string_left('ref: ')
	if ref == head || !ref.starts_with('refs/heads/') {
		return none
	}
	return recorded_git_ref(git_dir, ref)
}

// recorded_git_ref returns the object that the full ref name `ref` is recorded at in the files
// of the git repository folder `git_dir`. For an annotated tag, that is the tag object.
fn recorded_git_ref(git_dir string, ref string) ?string {
	if ref.contains('..') || ref.contains_any('\\\0\r\n') {
		return none
	}
	mut id := ''
	if loose := os.read_file(os.join_path(git_dir, ...ref.split('/'))) {
		id = loose.trim_space()
	} else {
		packed := os.read_lines(os.join_path_single(git_dir, 'packed-refs')) or { return none }
		for line in packed {
			if line.ends_with(' ' + ref) {
				id = line.all_before(' ')
				break
			}
		}
	}
	if is_git_object_id(id) {
		return id
	}
	return none
}

// head_is_at_tag reports whether the git checkout in `dir` is at the commit of the tag `tag`.
fn head_is_at_tag(dir string, tag string) bool {
	head := head_revision(dir)
	if head == '' || tag == '' {
		return false
	}
	// A lightweight tag names the commit itself. `recorded_git_head` tells whether the files
	// of this repository can be relied on.
	git_dir := os.join_path_single(dir, '.git')
	if recorded_git_head(git_dir) != none {
		if id := recorded_git_ref(git_dir, 'refs/tags/${tag}') {
			if id == head {
				return true
			}
		}
	}
	res := os.exec(['git', '-C', dir, 'rev-parse', '--verify', 'refs/tags/${tag}^{commit}'])
	return res.exit_code == 0 && res.output.trim_space() == head
}

// is_git_object_id reports whether `text` is the full name of a git object: the SHA-1 or
// SHA-256 digest of its content, in hexadecimal.
fn is_git_object_id(text string) bool {
	if text.len !in [40, 64] {
		return false
	}
	for c in text {
		if !c.is_digit() && !(c >= `a` && c <= `f`) {
			return false
		}
	}
	return true
}

// head_commit_unix_ts returns the time of the current HEAD of the git checkout
// in `dir`, as a unix timestamp, or 0 when it cannot be determined. `hg`
// checkouts are reported as 0.
fn head_commit_unix_ts(dir string) i64 {
	head_vcs := vcs_used_in_dir(dir) or { return 0 }
	if head_vcs != .git {
		return 0
	}
	res := os.exec_opt(['git', '-C', dir, 'log', '-1', '--format=%ct']) or { return 0 }
	if res.exit_code != 0 {
		return 0
	}
	return res.output.trim_space().i64()
}

// head_is_detached reports whether the git checkout in `dir` is not on a
// branch, e.g. after it was checked out at a locked revision, or cloned at a
// tag. A detached HEAD cannot be pulled; it has to be moved by hand.
fn head_is_detached(dir string) bool {
	os.exec_opt(['git', '-C', dir, 'symbolic-ref', '-q', 'HEAD']) or { return true }
	return false
}

// checkout switches the git checkout in `dir` to the revision `rev`, e.g. the
// full SHA recorded for a module in the lockfile of a project, and moves its
// submodules along. A revision that the checkout does not hold yet, like one
// that a teammate locked after this clone was made, is fetched from the origin
// first. `hg` checkouts are left untouched, since a lockfile records git
// revisions only. A failed checkout is an error: installing whatever HEAD the
// clone happens to sit on instead would silently defeat the pinning the
// lockfile exists for.
fn (vcs VCS) checkout(dir string, rev string) ! {
	if vcs != .git {
		return
	}
	if rev == '' || rev.starts_with('-') || rev.contains_any(' \0\r\n') {
		return error('refusing to checkout the invalid revision `${rev}`.')
	}
	if !git_has_commit(dir, rev) {
		// Fetch the branches of the origin explicitly, since a clone made at a tag
		// with `--single-branch` would otherwise fetch only that tag.
		fetch_args := ['git', '-C', dir, 'fetch', '--quiet', 'origin',
			'+refs/heads/*:refs/remotes/origin/*']
		vpm_log(@FILE_LINE, @FN, 'cmd: ${fetch_args}')
		fetch_res := os.exec(fetch_args)
		if fetch_res.exit_code != 0 {
			return error('failed to fetch `${rev}` from the origin of `${fmt_mod_path(dir)}`: ${fetch_res.output.trim_space()}')
		}
	}
	args := ['git', '-C', dir, 'checkout', '--quiet', rev]
	vpm_log(@FILE_LINE, @FN, 'cmd: ${args}')
	res := os.exec_opt(args) or {
		return error('failed to checkout `${rev}` in `${fmt_mod_path(dir)}`: ${err.msg()}')
	}
	if res.exit_code != 0 {
		return error('failed to checkout `${rev}` in `${fmt_mod_path(dir)}`: ${res.output.trim_space()}')
	}
	update_git_submodules(dir)!
}

// update_git_submodules moves the submodules of the git checkout in `dir` to the
// commits its HEAD records. A plain `git checkout` leaves them where the
// previous HEAD had them, which shows up as local changes that later installs
// refuse to overwrite.
fn update_git_submodules(dir string) ! {
	if !has_git_submodules(dir) {
		return
	}
	args := ['git', '-C', dir, 'submodule', 'update', '--init', '--recursive']
	vpm_log(@FILE_LINE, @FN, 'cmd: ${args}')
	res := os.exec(args)
	if res.exit_code != 0 {
		return error('failed to update the submodules of `${fmt_mod_path(dir)}`: ${res.output.trim_space()}')
	}
}

// has_git_submodules reports whether the git checkout in `dir` has submodules.
fn has_git_submodules(dir string) bool {
	return os.exists(os.join_path_single(dir, '.gitmodules'))
}

// git_has_commit reports whether the git checkout in `dir` holds the commit `rev`.
fn git_has_commit(dir string, rev string) bool {
	if rev != '' && rev == head_revision(dir) {
		return true
	}
	res := os.exec(['git', '-C', dir, 'cat-file', '-e', '${rev}^{commit}'])
	return res.exit_code == 0
}

// checkout_origin_url returns the source url recorded in the VCS metadata of
// the checkout in `dir`, or '' when it cannot be determined.
fn checkout_origin_url(dir string) string {
	existing_vcs := vcs_used_in_dir(dir) or { return '' }
	match existing_vcs {
		.git {
			res := os.exec_opt(['git', '-C', dir, 'remote', 'get-url', 'origin']) or {
				return ''
			}
			return res.output.trim_space()
		}
		.hg {
			res := os.exec_opt(['hg', '-R', dir, 'paths', 'default']) or { return '' }
			return res.output.trim_space()
		}
	}
}

// parse_git_version retrieves only the stable version part of the output of `git version`.
// For example: parse_git_version('git version 2.39.3')! will return just '2.39.3'.
pub fn parse_git_version(version string) !string {
	git_version_start := 'git version '
	// The output from `git version` varies, depending on how git was compiled. Here are some examples:
	// `git version 2.44.0` when compiled from source, or from brew on macos.
	// `git version 2.39.3 (Apple Git-146)` on macos with XCode's cli tools.
	// `git version 2.44.0.windows.1` on windows's Git Bash shell.
	if !version.starts_with(git_version_start) {
		return error('should start with `${git_version_start}`')
	}
	suffixed := version.all_after(git_version_start).all_before(' ').trim_space()
	parts := suffixed.split('.')
	pure_version_parts := parts[0..3]
	spure := pure_version_parts.join('.')
	return spure
}
