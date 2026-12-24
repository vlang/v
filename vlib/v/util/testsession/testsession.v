// Module testsession manages the temporary folders that test runs compile into.
module testsession

import os
import os.filelock
import time
import v.tempname

const folder_prefix = 'tsession_'
const lock_prefix = '.v_session_'
const lock_suffix = '.lock'
const keep_lock_suffix = '.keep.lock'
// A lock file younger than this may belong to a session that has not locked it yet.
const min_stale_age_seconds = 10
const shared_object_cache = 'v3_thirdparty_objs'
// shared_object_cache_pointer names the file that stands in for the link to the shared object
// cache, where links cannot be made (Windows without the privilege to create them).
pub const shared_object_cache_pointer = shared_object_cache + '.shared'
const binary_extensions = ['.o', '.obj', '.a', '.lib', '.exe', '.dll', '.dylib', '.so', '.pdb',
	'.ilk', '.exp', '.wasm']

// Lock marks a session folder as being used by this process. The operating system drops
// it when the process dies, whatever the reason.
pub struct Lock {
	path string
mut:
	file filelock.FileLock
}

// create makes the session folder `name` in `parent`, and returns its path.
pub fn create(parent string, name string, cache_root string, isolate_cache bool) !string {
	dir := os.join_path(parent, folder_prefix + name)
	os.mkdir_all(dir)!
	// The C objects of thirdparty code and native helpers are cached in VTMP too. Link the
	// session's cache folder to one in the module cache root, which the driver accepts, so
	// that each session does not compile them again (mbedtls alone is ~100 objects). Where
	// links cannot be made, a pointer file names the shared folder instead.
	if !isolate_cache {
		share_object_cache(dir, os.join_path(cache_root, shared_object_cache), true)
	}
	// A test session must not inherit an unrelated `v.mod` from the shared temp
	// directory, or from whatever contains it. The explicit project-boundary
	// marker ends the upward search there.
	os.write_file(os.join_path(dir, '.v.mod.stop'), '')!
	return dir
}

// share_object_cache makes the session folder `dir` use the object cache `shared_objects`,
// through a link when `use_link` is set and the link can be made, otherwise through a
// pointer file that `object_cache_dir` follows.
fn share_object_cache(dir string, shared_objects string, use_link bool) {
	os.mkdir_all(shared_objects) or { return }
	if use_link {
		os.symlink(shared_objects, os.join_path(dir, shared_object_cache)) or {}
		if os.is_link(os.join_path(dir, shared_object_cache)) {
			return
		}
	}
	os.write_file(os.join_path(dir, shared_object_cache_pointer), os.real_path(shared_objects)) or {}
}

// object_cache_dir returns the folder of cached native objects for builds in `vtmp`. It is
// `<vtmp>/v3_thirdparty_objs`, unless that does not exist and a test session that could not
// link it to the shared cache named the shared folder in a pointer file.
pub fn object_cache_dir(vtmp string) string {
	own := os.join_path(vtmp, shared_object_cache)
	if os.exists(own) {
		return own
	}
	pointer := os.join_path(vtmp, shared_object_cache_pointer)
	if !os.is_file(pointer) {
		return own
	}
	shared := (os.read_file(pointer) or { return own }).trim_space()
	if shared == '' || os.base(shared) != shared_object_cache || !os.is_dir(shared) {
		return own
	}
	return shared
}

// acquire locks the session folder `dir`. The lock file records in its name the owner and
// whether the session should be kept, since reading the file would drop a POSIX lock on it.
pub fn acquire(dir string, keep bool) Lock {
	suffix := if keep { keep_lock_suffix } else { lock_suffix }
	path := os.join_path(dir, '${lock_prefix}${os.getpid()}${suffix}')
	os.write_file(path, '') or {}
	mut file := filelock.new_file(path, mode: .exclusive)
	file.try_acquire()
	return Lock{
		path: path
		file: file
	}
}

// release unlocks the session folder, and removes the lock file.
pub fn (mut l Lock) release() {
	if l.path == '' {
		return
	}
	l.file.release()
	os.rm(l.path) or {}
}

// remove_stale cleans up the session folders in `parent`, whose owners were killed.
// Folders without a lock file are left alone: finished sessions have none.
pub fn remove_stale(parent string) {
	for entry in os.ls(parent) or { return } {
		if !entry.starts_with(folder_prefix) {
			continue
		}
		dir := os.join_path(parent, entry)
		if os.is_link(dir) {
			continue
		}
		for name in os.ls(dir) or { continue } {
			if !name.starts_with(lock_prefix) || !name.ends_with(lock_suffix) {
				continue
			}
			// POSIX locks do not exclude their own process.
			if name[lock_prefix.len..].all_before('.') == os.getpid().str() {
				break
			}
			path := os.join_path(dir, name)
			stat := os.lstat(path) or { break }
			if time.now().unix() - stat.mtime < min_stale_age_seconds {
				break
			}
			mut file := filelock.new_file(path, mode: .exclusive)
			if !file.try_acquire() {
				break
			}
			file.release()
			if name.ends_with(keep_lock_suffix) {
				remove_binaries(dir)
				os.rm(path) or {}
			} else {
				remove(dir)
			}
			break
		}
	}
}

// remove_tree deletes the session folder `dir` once. On Windows it goes through
// os.windows_extended_path(), whose comment says which names that reaches. An empty `dir` is an
// error.
pub fn remove_tree(dir string) ! {
	if dir == '' {
		// os.abs_path would make it the current folder.
		return error('remove_tree() expects a folder, not an empty string')
	}
	$if windows {
		extended := os.windows_extended_path(os.abs_path(dir))
		if os.is_dir(extended) {
			os.rmdir_all(extended)!
			return
		}
	}
	os.rmdir_all(dir)!
}

// remove deletes the session folder `dir`. Retry while interrupted children, or a virus
// scanner, still use its files.
pub fn remove(dir string) {
	for _ in 0 .. 10 {
		remove_tree(dir) or {}
		if !os.exists(dir) {
			return
		}
		time.sleep(50 * time.millisecond)
	}
}

// remove_binaries deletes the compiled files in `dir`, recursively, and keeps all others.
// It does not follow links, which may lead to shared caches.
pub fn remove_binaries(dir string) {
	for entry in os.ls(dir) or { return } {
		path := os.join_path(dir, entry)
		if os.is_link(path) {
			continue
		}
		if os.is_dir(path) {
			if entry.ends_with('.dSYM') {
				os.rmdir_all(path) or {}
			} else {
				remove_binaries(path)
			}
		} else if !entry.starts_with(lock_prefix) && is_compiled_file(path) {
			os.rm(path) or {}
		}
	}
}

// remove_empty_folders deletes the folders inside `dir` that hold no files.
pub fn remove_empty_folders(dir string) {
	for entry in os.ls(dir) or { return } {
		path := os.join_path(dir, entry)
		if !os.is_link(path) && os.is_dir(path) {
			remove_empty_folders(path)
			if os.is_dir_empty(path) {
				os.rmdir(path) or {}
			}
		}
	}
}

fn is_compiled_file(path string) bool {
	stat := os.lstat(path) or { return false }
	// Opening a fifo would block.
	if stat.get_filetype() != .regular {
		return false
	}
	if os.file_ext(path).to_lower_ascii() in binary_extensions {
		return true
	}
	mut file := os.open(path) or { return false }
	head := file.read_bytes(64)
	file.close()
	if head.len < 8 {
		return false
	}
	magic := head[..4].hex()
	return magic in ['7f454c46', 'feedface', 'feedfacf', 'cefaedfe', 'cffaedfe', 'cafebabe', '0061736d']
		|| head[..8].bytestr() == '!<arch>\n' || (head[0] == `M` && head[1] == `Z` && 0 in head)
}

// Run is the session of a test that the compiler runs itself, as in `v file_test.v`.
pub struct Run {
	dir  string
	keep bool
mut:
	lock Lock
}

// begin_run creates a session for a directly executed test, and sets it in `environment`.
// A test that is already part of a session uses that one.
pub fn begin_run(mut environment map[string]string) Run {
	parent := os.vtmp_dir()
	if os.file_name(parent).starts_with(folder_prefix) {
		return Run{}
	}
	remove_stale(parent)
	isolate_cache := os.getenv('V3_TEST_ISOLATE_CACHE') == '1'
	configured_cache := os.getenv('V3CACHE')
	cache_root := if configured_cache == '' { parent } else { configured_cache }
	dir := create(parent, tempname.unique_token(), cache_root, isolate_cache) or { return Run{} }
	environment['VTMP'] = dir
	if configured_cache == '' && !isolate_cache {
		environment['V3CACHE'] = cache_root
	}
	keep := os.getenv('VTEST_KEEP_SESSION') == '1'
	return Run{
		dir:  dir
		keep: keep
		lock: acquire(dir, keep)
	}
}

// end removes what the test left in its session.
pub fn (mut r Run) end() {
	if r.dir == '' {
		return
	}
	r.lock.release()
	if r.keep {
		remove_binaries(r.dir)
		println('> vtmp_dir: ${r.dir}')
	} else {
		remove(r.dir)
	}
}
