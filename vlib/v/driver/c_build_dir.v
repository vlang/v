module driver

import os
import os.filelock

// A token alone does not establish ownership, and a PID alone cannot tell us
// whether a build is still running.
const v3_c_build_dir_marker = '.v-cc-staging'
const v3_c_build_lock_name = '.v-cc-lock'

struct V3CBuildDirLock {
mut:
	dir       string
	file_lock filelock.FileLock
}

const v3_c_build_dir_lock = &V3CBuildDirLock{}

// Only mark a directory we created. Publish the marker after locking so a
// concurrent build can never mistake a new directory for an abandoned one.
// If locking is unavailable, keep the normal cleanup at the end of the build.
fn v3_create_c_build_dir(dir string, temporary bool) ! {
	if !temporary {
		v_mkdir_all_shared(dir)!
		return
	}
	v_mkdir_all_shared(os.dir(dir))!
	os.mkdir(dir)!
	path := os.join_path_single(dir, v3_c_build_lock_name)
	os.write_file(path, '') or { return }
	mut file_lock := filelock.new_file(path)
	if !file_lock.try_acquire() {
		return
	}
	os.write_file(os.join_path_single(dir, v3_c_build_dir_marker), '') or {
		file_lock.release()
		return
	}
	// Only the driver thread sets up the staging directory of this build.
	mut held := unsafe { v3_c_build_dir_lock }
	held.dir = dir
	held.file_lock = file_lock
}

fn v3_release_c_build_dir(dir string) {
	// Probe directories also use cleanup_c_build_dir. Only release this build's lock.
	mut held := unsafe { v3_c_build_dir_lock }
	if held.dir == dir {
		held.file_lock.release()
		held.dir = ''
	}
}

// Only a previous build of this exact output can have left this name and
// marker. Never follow links or wait for a concurrent build to finish.
fn v3_cleanup_stale_c_build_dirs(bin_file string) {
	parent := v_output_dir(bin_file)
	prefix := '.' + os.base(bin_file) + '.v3cc.'
	entries := os.ls(parent) or { return }
	for entry in entries {
		if !entry.starts_with(prefix) {
			continue
		}
		token := entry[prefix.len..].split('.')
		// POSIX record locks are per-process. Never probe our own lock.
		if token.len != 3 || !token.all(it.len > 0 && it.bytes().all(it.is_digit()))
			|| token[0] == os.getpid().str() {
			continue
		}
		dir := os.join_path_single(parent, entry)
		marker := os.join_path_single(dir, v3_c_build_dir_marker)
		if os.is_link(dir) || !os.is_dir(dir) || os.is_link(marker) || !v3_c_debug_empty_file(marker) {
			continue
		}
		path := os.join_path_single(dir, v3_c_build_lock_name)
		if os.is_link(path) || !v3_c_debug_empty_file(path) {
			continue
		}
		mut file_lock := filelock.new_file(path)
		if !file_lock.try_acquire() {
			continue
		}
		removed := v3_remove_staged_c_files(dir, marker)
		file_lock.release()
		if removed {
			os.rm(path) or { continue }
			os.rmdir(dir) or {}
		}
	}
}

// Skip a directory containing anything we don't recognize. Never recurse into
// a directory left by another process, even when it carries our marker.
fn v3_remove_staged_c_files(dir string, marker string) bool {
	if os.is_link(dir) || os.is_link(marker) || !v3_c_debug_empty_file(marker) {
		return false
	}
	entries := os.ls(dir) or { return false }
	mut files := []string{}
	for entry in entries {
		if entry in [v3_c_build_dir_marker, v3_c_build_lock_name] {
			continue
		}
		if entry !in ['src.c', 'cache_plan.c', 'main.c', 'full.c', 'retained_full.c', 'out', 'out.exe',
			'out.obj', v_program_dependency_file, v_linker_report_file] {
			return false
		}
		path := os.join_path_single(dir, entry)
		info := os.stat(path) or { return false }
		if os.is_link(path) || info.get_filetype() != .regular {
			return false
		}
		files << path
	}
	for path in files {
		os.rm(path) or { return false }
	}
	os.rm(marker) or { return false }
	return true
}
