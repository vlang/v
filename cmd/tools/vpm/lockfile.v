// Copyright (c) 2019-2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module main

import crypto.sha256
import json2
import os
import time

// The name of the lockfile, recorded next to the `v.mod` of a project.
const lockfile_name = 'v.mod.lock'

// The version of the lockfile format that this vpm writes and reads.
const lockfile_version = 1

// LockedModule records how one dependency of a project was resolved, so that
// the very same sources can be installed again later.
pub struct LockedModule {
pub:
	// requested is the effective dependency string, including a root override
	// when present and any `@version` suffix.
	requested string
	// resolved is the selected revision: the requested tag for `@tag`
	// installs, the version chosen by a resolver once version ranges exist,
	// or a pseudo-version of the checkout HEAD otherwise.
	resolved string
	// revision is the full SHA of the resolved commit.
	revision string
	// url is the source the module was cloned from.
	url string
	// hash is the SHA256 of the module's file content, used for integrity
	// verification and content-addressable storage.
	hash string
}

// LockFile holds the resolved revisions of the dependencies of a project.
// The entries are keyed by the module name as written in the `v.mod`
// dependencies, without any `@version` suffix. When a module is resolved
// from a non-default registry, the key is qualified as `name@registry:version`
// to prevent two registries serving the same name from collapsing onto one
// entry.
pub struct LockFile {
pub:
	version int
mut:
	modules map[string]LockedModule
}

// LockScope collects the resolved dependency revisions of one install run that
// is anchored to a project (a directory with a `v.mod`), so that they can be
// recorded in the lockfile of the project once all installs succeeded. A run
// without a project in scope keeps `active` false, and nothing is locked.
struct LockScope {
mut:
	dir           string
	active        bool
	entries       map[string]LockedModule
	complete      bool
	resolved_keys []string
}

// lockfile_path returns the path of the lockfile of the project in `dir`.
fn lockfile_path(dir string) string {
	return os.join_path(dir, lockfile_name)
}

// lockfile_module_key strips the `@version` suffix from the dependency string
// `dep`, the same way vpm splits a requested version away while installing.
// The result is the name a module is keyed under in a lockfile. When the
// dependency string carries a registry qualifier (`name@registry:version`),
// the key is qualified as `name@registry:version` to prevent two registries
// serving the same name from collapsing onto one entry.
fn lockfile_module_key(dep string) string {
	if dep.starts_with('git@') {
		if dep.count('@') > 1 {
			return dep.all_before_last('@')
		}
		return dep
	}
	ident, version := dep.rsplit_once('@') or { dep, '' }
	if version != '' && version.contains(':') {
		return '${ident}@${version}'
	}
	return ident
}

// read_lockfile reads and parses the lockfile of the project in `dir`. It
// returns an error when the file is missing, or does not hold a valid lockfile,
// including one written in a newer format version.
pub fn read_lockfile(dir string) !LockFile {
	path := lockfile_path(dir)
	data := os.read_file(path) or {
		return error('failed to read `${path}`: ${err.msg()}')
	}
	lf := json2.decode[LockFile](data) or {
		return error('failed to parse `${path}`: ${err.msg()}')
	}
	if lf.version < 1 {
		return error('invalid `${path}`: it records no valid format version.')
	}
	if lf.version > lockfile_version {
		return error('unsupported `${path}` version ${lf.version}; this vpm understands versions up to ${lockfile_version}.')
	}
	return lf
}

// write_lockfile writes `lf` as the lockfile of the project in `dir`, with its
// modules sorted by name, so that the file does not change with the order in
// which they were resolved.
pub fn write_lockfile(dir string, lf LockFile) ! {
	path := lockfile_path(dir)
	mut sorted := LockFile{
		version: lf.version
		modules: map[string]LockedModule{}
	}
	for name in lf.modules.keys().sorted() {
		sorted.modules[name] = lf.modules[name]
	}
	os.write_file(path, json2.encode(sorted, prettify: true) + '\n')!
}

// upsert adds the lock entry `m` for the module `name`, replacing any entry
// that was recorded for it before.
pub fn (mut lf LockFile) upsert(m LockedModule, name string) {
	lf.modules[name] = m
}

// remove drops the lock entry of the module `name`. Removing an unknown module
// leaves the lockfile unchanged.
pub fn (mut lf LockFile) remove(name string) {
	lf.modules.delete(name)
}

// dir_sha256 hashes package paths, file bytes and symbolic-link targets.
// VCS metadata is excluded so independent clones of one revision have the same hash.
// Length framing distinguishes filenames and different splits of file content.
fn dir_sha256(dir string) !string {
	mut digest := sha256.new()
	files := package_hash_files(dir, '')!
	for relative in files {
		path := os.join_path(dir, relative)
		name := relative.replace(os.path_separator, '/')
		kind := if os.is_link(path) { 'link' } else { 'file' }
		data := if kind == 'link' { os.readlink(path)!.bytes() } else { os.read_bytes(path)! }
		digest.write('${kind}:${name.len}:${name}:${data.len}:'.bytes())!
		digest.write(data)!
	}
	return digest.sum([]u8{}).hex()
}

fn package_hash_files(root string, relative string) ![]string {
	mut files := []string{}
	for name in os.ls(os.join_path(root, relative))!.sorted() {
		if name in ['.git', '.hg', '.svn'] { continue }
		if relative == '' && name == binary_directory { continue }
		child := os.join_path(relative, name)
		path := os.join_path(root, child)
		if !os.is_link(path) && os.is_dir(path) {
			files << package_hash_files(root, child)!
		} else {
			files << child
		}
	}
	return files
}

// pseudo_version returns a deterministic version-like identifier of a commit,
// in the form `v0.0.0-<UTC time of ts>-<first 12 chars of sha>`, e.g.
// `v0.0.0-20240102150405-0123456789ab`. It is recorded as the `resolved`
// version of dependencies that were requested without a tag.
fn pseudo_version(ts i64, sha string) string {
	utc := time.unix(ts).custom_format('YYYYMMDDHHmmss')
	short_sha := if sha.len >= 12 { sha[0..12] } else { sha }
	return 'v0.0.0-${utc}-${short_sha}'
}

// project_lockfile_dir returns the directory of the project in scope for the
// current command, or '' when there is none: the local project root under
// `--local`, or the working directory when it holds a `v.mod`. Only runs that
// resolve the dependencies of a project in scope like this record a lockfile.
fn project_lockfile_dir() string {
	if settings.is_local {
		root := settings.vmodules_path
		if os.exists(os.join_path(root, 'v.mod')) {
			return root
		}
		return ''
	}
	wd := os.real_path(os.getwd())
	// A directory inside a workspace anchors its lockfile to the workspace root.
	root := workspace_root(wd)
	if root != '' {
		return root
	}
	return ''
}

// begin anchors the install run to the project in scope, when there is one,
// and loads the entries of its existing lockfile, so that dependency
// resolution can use the recorded revisions. With `--locked`, a run anchored
// to a project without a lockfile is reported as an error instead.
fn (mut scope LockScope) begin() {
	dir := project_lockfile_dir()
	if dir == '' {
		if settings.is_locked {
			vpm_error('`--locked` applies to installing the dependencies of a project (a directory with a `v.mod`), but there is no project in scope.',
				details: 'Run `v install --locked` inside the project directory.'
			)
			exit(1)
		}
		verbose_println('No project v.mod in scope; not recording a lockfile.')
		return
	}
	scope.dir = dir
	scope.active = true
	scope.entries = map[string]LockedModule{}
	lock_path := lockfile_path(dir)
	if !os.exists(lock_path) {
		if settings.is_locked {
			vpm_error('`--locked` requires a lockfile, but `${fmt_mod_path(lock_path)}` does not exist.',
				details: 'Run `v install` without `--locked` once, to record one first.'
			)
			exit(1)
		}
		return
	}
	lf := read_lockfile(dir) or {
		vpm_error(err.msg())
		exit(1)
	}
	scope.entries = lf.modules
}

// locked_content_mismatch describes how the module at `path` differs from the
// content hash `entry` recorded, or returns '' when it matches or when the
// entry has no hash (a lockfile written before hashes were recorded).
//
// The git revision alone is not evidence that what will be imported is what
// was locked: a checkout can keep its HEAD while files change, and ignored
// files are invisible to the local-changes guard that protects installs.
fn locked_content_mismatch(path string, entry LockedModule) string {
	if entry.hash == '' {
		return ''
	}
	actual := dir_sha256(path) or { return 'cannot be hashed: ${err.msg()}' }
	if actual != entry.hash {
		return 'lockfile records `${entry.hash}`, but the installed content hashes to `${actual}`'
	}
	return ''
}

// record adds the resolved state of a freshly installed or updated module `m`
// to the lock scope of the run. Modules without a dependency string, and
// modules whose revision cannot be determined, like `hg` checkouts, are not
// recorded.
fn (mut scope LockScope) record(m Module) {
	if !scope.active || m.requested == '' {
		return
	}
	revision := head_revision(m.install_path)
	if revision == '' {
		verbose_println('Not locking `${m.name}`: no git revision was found in `${m.install_path_fmted}`.')
		return
	}
	resolved := if m.version != '' {
		m.version
	} else {
		pseudo_version(head_commit_unix_ts(m.install_path), revision)
	}
	key := lockfile_module_key(m.requested)
	scope.entries[key] = LockedModule{
		requested: m.requested
		resolved:  resolved
		revision:  revision
		url:       m.url
		hash:      dir_sha256(m.install_path) or {
			vpm_error(err.msg())
			exit(1)
		}
	}
	verbose_println('Locked `${m.name}` at revision `${revision}`.')
}

// finish writes the resolved graph of a complete project run, or merges entries
// from a partial install into its existing lockfile. Frozen runs never write.
// It does nothing when no project or resolved dependency is in scope.
fn (mut scope LockScope) finish() {
	if !scope.active || scope.entries.len == 0 || settings.is_frozen {
		return
	}
	lock_path := lockfile_path(scope.dir)
	mut lf := LockFile{
		version: lockfile_version
		modules: map[string]LockedModule{}
	}
	if os.exists(lock_path) && !scope.complete {
		lf = read_lockfile(scope.dir) or {
			vpm_error(err.msg())
			exit(1)
		}
	}
	for name, entry in scope.entries {
		if scope.complete && name !in scope.resolved_keys { continue }
		lf.upsert(entry, name)
	}
	write_lockfile(scope.dir, lf) or {
		vpm_error('failed to write `${fmt_mod_path(lock_path)}`: ${err.msg()}')
		exit(1)
	}
	verbose_println('Recorded ${scope.entries.len} locked module(s) in `${fmt_mod_path(lock_path)}`.')
}

// entry_for returns the lock entry recorded for the dependency string `dep`,
// when the run is anchored to a project whose lockfile lists it.
fn (scope &LockScope) entry_for(dep string) ?LockedModule {
	if !scope.active {
		return none
	}
	return scope.entries[lockfile_module_key(dep)] or { none }
}

// lock_mismatch describes how the lock entry `entry` differs from the
// dependency string `dep` that is cloned from `url`, or returns '' when the
// entry applies to it. An entry only applies while the project asks for the
// very dependency string, and source, it was recorded for: an entry naming
// another source, e.g. after an edit of the lockfile alone, does not.
fn lock_mismatch(entry LockedModule, dep string, url string) string {
	if entry.requested != dep {
		return 'records `${entry.requested}` for it'
	}
	if normalized_clone_source(entry.url) != normalized_clone_source(url) {
		return 'records it from `${entry.url}`, not from `${url}`'
	}
	_, constraint := dep.rsplit_once('@') or { dep, '' }
	if is_version_range(constraint) && !tag_satisfies_range(entry.resolved, constraint) {
		return 'records the resolved tag `${entry.resolved}` outside `${constraint}`'
	}
	return ''
}

// locked_entry returns the lock entry of the dependency string `dep` that is
// cloned from `url`, when the lockfile of the project in scope records one that
// applies to it.
fn (scope &LockScope) locked_entry(dep string, url string) ?LockedModule {
	entry := scope.entry_for(dep)?
	if lock_mismatch(entry, dep, url) != '' {
		return none
	}
	return entry
}

// clone_module_source clones the source of the dependency `dep` from `url` at
// `version` into `tmp_path`. When the lock scope of the run records `dep` from
// the same source, its exact revision is checked out, instead of resolving the
// latest HEAD. With `--locked`, a dependency that the lockfile does not record,
// or records under a different dependency string or source, is reported as an
// error instead of being resolved.
fn clone_module_source(vcs VCS, dep string, url string, version string, tmp_path string, mut scope LockScope) !string {
	if is_version_range(version) && vcs != .git {
		return error('semantic version ranges are supported only for Git repositories')
	}
	if entry := scope.entry_for(dep) {
		mismatch := lock_mismatch(entry, dep, url)
		if mismatch != '' {
			if settings.is_locked {
				vpm_error('cannot install `${dep}` with `--locked`: `${lockfile_name}` in `${fmt_mod_path(scope.dir)}` ${mismatch}.',
					details: 'Update the lockfile by running `v install` without `--locked`, or remove `${fmt_mod_path(lockfile_path(scope.dir))}` to start over.'
				)
				exit(1)
			}
			verbose_println('`${dep}` changed since it was locked (`${lockfile_name}` ${mismatch}); resolving it anew.')
		} else {
			verbose_println('Cloning `${url}` at the locked revision `${entry.revision}` ...')
			// A dependency pinned at a tag is cloned at that tag, the same as without
			// a lockfile, so that `v update` and `v outdated` leave it there.
			// Ranges retain the locked tag and commit, without listing newer tags.
			// Cloning all refs also permits a locked tag that has since been deleted.
			clone_version := if is_version_range(version) { '' } else { version }
			vcs.clone(url, clone_version, tmp_path)!
			vcs.checkout(tmp_path, entry.revision)!
			if entry.hash != '' {
				actual_hash := dir_sha256(tmp_path)!
				if actual_hash != entry.hash {
					return error('content hash mismatch for `${dep}`: lockfile records `${entry.hash}`, but cloned content hashes to `${actual_hash}`')
				}
			}
			return if is_version_range(version) { entry.resolved } else { version }
		}
	} else if settings.is_locked && scope.active {
		vpm_error('cannot install `${dep}` with `--locked`: `${lockfile_name}` in `${fmt_mod_path(scope.dir)}` has no entry for it.',
			details: 'Run `v install` without `--locked` once, to record it in the lockfile.'
		)
		exit(1)
	}
	resolved := vcs.resolve_version(url, version)!
	vcs.clone(url, resolved, tmp_path)!
	return resolved
}

// resolve_and_lock verifies selected candidate manifests and ranged checkout revisions
// before installation. Parsing has already discovered the selected dependency graph;
// choosing alternate candidates jointly belongs to the project graph resolver.
fn resolve_and_lock(modules []Module, scope LockScope) ! {
	for m in modules {
		check_min_v(m.manifest, m.name)!
		if m.version_range == '' { continue }
		if !module_satisfies(m, m.version_range) {
			return error('selected `${m.version}` for `${m.name}` does not satisfy `${m.version_range}`')
		}
		if entry := scope.locked_entry(m.requested, m.url) {
			if entry.resolved == m.version && entry.revision == head_revision(m.tmp_path) {
				continue
			}
		}
		// An exact branch may share its commit with a tag satisfying a later range.
		selected_tag := if tag_satisfies_range(m.version, m.version_range) {
			m.version
		} else {
			checkout_satisfying_tag(m.tmp_path, m.version_range)
		}
		result := os.exec(['git', '-C', m.tmp_path, 'rev-parse', '--verify',
			'refs/tags/${selected_tag}^{commit}'])
		if result.exit_code != 0 || result.output.trim_space() != head_revision(m.tmp_path) {
			return error('candidate checkout for `${m.name}` is not at selected tag `${selected_tag}`')
		}
	}
}

fn fetch_tags(url string) ![]string {
	res := os.exec(['git', 'ls-remote', '--tags', '--refs', '--', url])
	if res.exit_code != 0 {
		return error('failed to list tags from `${url}`: ${res.output.trim_space()}')
	}
	mut tags := []string{}
	for line in res.output.split_into_lines() {
		fields := line.split('\t')
		if fields.len == 2 && fields[1].starts_with('refs/tags/') {
			tags << fields[1].trim_string_left('refs/tags/')
		}
	}
	return tags
}

// refresh_lock_entries records the updated revisions of the modules pulled by
// `v update` in the lockfile of the project in scope, when one exists. Entries
// are matched by clone source, so only modules the project actually holds are
// refreshed, and a project without a lockfile is left alone. Entries of
// dependencies requested at a version, like `vsl@v0.1.50`, are never refreshed.
fn refresh_lock_entries(results []UpdateResult) {
	dir := project_lockfile_dir()
	if dir == '' {
		return
	}
	lock_path := lockfile_path(dir)
	if !os.exists(lock_path) {
		return
	}
	mut lf := read_lockfile(dir) or {
		vpm_error(err.msg())
		return
	}
	mut refreshed := map[string]LockedModule{}
	for res in results {
		if !res.success || res.install_path == '' {
			continue
		}
		origin := checkout_origin_url(res.install_path)
		revision := head_revision(res.install_path)
		if origin == '' || revision == '' {
			continue
		}
		canonical_origin := normalized_clone_source(origin)
		for name, entry in lf.modules {
			// A dependency pinned at a tag stays locked at that tag; it is not what
			// a pulled checkout of the default branch holds.
			if lockfile_module_key(entry.requested) != entry.requested {
				continue
			}
			canonical_entry_url := normalized_clone_source(entry.url)
			if canonical_entry_url != canonical_origin {
				continue
			}
			updated := LockedModule{
				requested: entry.requested
				resolved:  pseudo_version(head_commit_unix_ts(res.install_path), revision)
				revision:  revision
				url:       entry.url
				hash:      dir_sha256(res.install_path) or {
					vpm_error(err.msg())
					return
				}
			}
			refreshed[name] = updated
		}
	}
	if refreshed.len == 0 {
		return
	}
	for name, entry in refreshed {
		lf.upsert(entry, name)
		verbose_println('Refreshed the lock entry for `${name}` at revision `${entry.revision}`.')
	}
	write_lockfile(dir, lf) or {
		vpm_error('failed to write `${fmt_mod_path(lock_path)}`: ${err.msg()}')
	}
}

// remove_lock_entries drops the entries of a removed module from the lockfile
// of the project in scope, when one exists. Entries are matched by the name
// the module was removed under, or by its clone source, since the dependency
// string of the project may spell the module differently.
fn remove_lock_entries(ident string, url string) {
	dir := project_lockfile_dir()
	if dir == '' {
		return
	}
	lock_path := lockfile_path(dir)
	if !os.exists(lock_path) {
		return
	}
	mut lf := read_lockfile(dir) or {
		vpm_error(err.msg())
		return
	}
	canonical_url := if url != '' { normalized_clone_source(url) } else { '' }
	mut removed := []string{}
	for name, entry in lf.modules {
		if name == ident || name == lockfile_module_key(ident) {
			removed << name
			continue
		}
		if canonical_url != '' {
			canonical_entry_url := normalized_clone_source(entry.url)
			if canonical_entry_url == canonical_url {
				removed << name
			}
		}
	}
	if removed.len == 0 {
		return
	}
	for name in removed {
		lf.remove(name)
	}
	write_lockfile(dir, lf) or {
		vpm_error('failed to write `${fmt_mod_path(lock_path)}`: ${err.msg()}')
		return
	}
	println('Removed `${removed.join('`, `')}` from `${fmt_mod_path(lock_path)}`.')
}
