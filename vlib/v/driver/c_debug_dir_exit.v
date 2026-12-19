@[has_globals]
module driver

import os
import os.filelock

// The lock must stay at the same path while the build renames and replaces its
// directories. Keep one file per parent, with a byte range per output. Never
// unlink it on unlock, since a contender may already have the old file open.
const v3_c_debug_dir_lock = &V3CachePopulationLock{}

// A FIFO can also have size zero. Opening one for the lock would block.
fn v3_c_debug_empty_file(path string) bool {
	info := os.stat(path) or { return false }
	return info.get_filetype() == .regular && info.size == 0
}

fn v3_lock_c_debug_dir(dir string) ! {
	parent := os.dir(dir)
	v_mkdir_all_shared(parent)!
	path := os.join_path_single(parent, '.v-cg.lock')
	if os.is_link(path) || (os.exists(path) && !v3_c_debug_empty_file(path)) {
		return error('invalid lock file ${path}')
	}
	mut file := os.open_file(path, 'a')!
	file.close()
	// A case-insensitive filesystem can map two spellings to the same output.
	slot := u64(os.base(dir).to_lower().hash() & 0x7fffffff)
	mut file_lock := filelock.new_file(path, mode: .exclusive, start: slot, len: 1)
	if !file_lock.try_acquire() {
		return error('another build may be using this output')
	}
	mut held := unsafe { v3_c_debug_dir_lock }
	held.file_lock = file_lock
	held.acquired = true
}

fn v3_unlock_c_debug_dir() {
	mut held := unsafe { v3_c_debug_dir_lock }
	if held.acquired {
		held.file_lock.release()
		held.acquired = false
	}
}

// A restart can wait for a child process even when restoring the sources
// failed. Leave the backup for the child's setup, and make sure the parent's
// exit hook can no longer touch the child's directory after releasing the lock.
fn v3_prepare_c_build_restart(dir string) {
	cleanup_c_build_dir(dir)
	if !v3_c_debug_dir_lock.acquired {
		return
	}
	// A caller that already tried cleanup can pass an empty path.
	watched := v3_watched_c_debug_dir()
	if watched != '' {
		v3_keep_c_debug_dir_untouched(watched)
		v3_unwatch_c_debug_dir()
	}
	v3_unlock_c_debug_dir()
}

// A fixed name alone does not identify a compiler-owned directory.
const v3_c_debug_dir_marker = '.v-cg-sources'

// Recursive removal can delete the marker even if another file is still
// open. Keep a partially removed directory identifiable for the next build.
fn v3_remove_c_debug_dir(dir string) {
	marker := os.join_path_single(dir, v3_c_debug_dir_marker)
	marked := os.is_file(marker)
	os.rmdir_all(dir) or {
		if marked && os.is_dir(dir) && !os.exists(marker) {
			os.write_file(marker, '') or {}
		}
	}
}

fn v3_check_c_debug_paths(dir string) ! {
	for path in [dir, v3_c_debug_dir_set_aside(dir), v3_c_debug_dir_interrupted(dir)] {
		marker := os.join_path_single(path, v3_c_debug_dir_marker)
		if os.is_link(path) || (os.exists(path) && (!os.is_dir(path) || os.is_link(marker)
			|| !v3_c_debug_empty_file(marker))) {
			// A crash can also leave an unmarked directory beside a valid
			// backup. The backup alone does not identify the other directory.
			return error('it cannot verify ownership of ${path}. Move ${path} aside and build again. Nothing was changed.')
		}
	}
	retired := v3_c_debug_dir_retired(dir)
	if os.is_link(retired) || (os.exists(retired) && !v3_c_debug_empty_file(retired)) {
		return error('it cannot verify ownership of ${retired}. Move ${retired} aside and build again. Nothing was changed.')
	}
}

// A `-cg` build sets the C sources of the executable in place aside while it runs (see
// v3_set_aside_c_debug_dir), and a build that fails has to give them back. A build has many
// ways to end: `run` alone has dozens of `exit()` calls after that point, and the functions it
// calls have their own. So giving the sources back does not depend on every one of them
// calling cleanup_c_build_dir: an exit hook does it for whichever exit is taken. The path is
// kept in fixed storage, out of the stage arenas that a build frees while it runs.
const max_c_debug_dir_path = 4096

__global v3_c_debug_dir_watched [4096]u8
__global v3_c_debug_dir_watched_len int
__global v3_c_debug_dir_watched_pid int
__global v3_c_debug_dir_watched_tid u64
__global v3_c_debug_dir_hook_registered bool
__global v3_c_debug_dir_untouched [4096]u8
__global v3_c_debug_dir_untouched_len int

// v3_keep_c_debug_dir_untouched records `cc_dir` as a directory this process must not change:
// a `-cg` build was refused there, and what it holds belongs to the executable in place. A
// path too long for the storage cannot be recorded; it is not watched either, and the build
// ends where it was refused.
fn v3_keep_c_debug_dir_untouched(cc_dir string) {
	v3_c_debug_dir_untouched_len = 0
	if cc_dir.len == 0 || cc_dir.len >= max_c_debug_dir_path {
		return
	}
	for i in 0 .. cc_dir.len {
		v3_c_debug_dir_untouched[i] = cc_dir[i]
	}
	v3_c_debug_dir_untouched_len = cc_dir.len
}

// v3_forget_untouched_c_debug_dir is called when a `-cg` build is tried again.
fn v3_forget_untouched_c_debug_dir() {
	v3_c_debug_dir_untouched_len = 0
}

// v3_untouched_c_debug_dir returns the directory a refused build left alone, or '' for none.
fn v3_untouched_c_debug_dir() string {
	if v3_c_debug_dir_untouched_len == 0 {
		return ''
	}
	mut path := []u8{cap: v3_c_debug_dir_untouched_len}
	for i in 0 .. v3_c_debug_dir_untouched_len {
		path << v3_c_debug_dir_untouched[i]
	}
	return path.bytestr()
}

// v3_watch_c_debug_dir records `cc_dir` as the `-cg` directory of this build: if the process
// ends while a directory is still set aside for it, the exit hook gives that one back.
fn v3_watch_c_debug_dir(cc_dir string) {
	v3_watch_c_debug_dir_as(cc_dir, c_debug_dir_armed)
}

// v3_watch_c_debug_dir_as is v3_watch_c_debug_dir with the state the signal word is left at:
// `setting aside` for a build that is about to move the directory and does not know yet
// whether it can.
fn v3_watch_c_debug_dir_as(cc_dir string, state u64) {
	if cc_dir.len == 0 || cc_dir.len >= max_c_debug_dir_path {
		v3_c_debug_dir_watched_len = 0
		v3_disarm_c_debug_dir_signals()
		return
	}
	// An interrupt does not run the exit hook: see c_debug_dir_signal.c.v.
	v3_arm_c_debug_dir_signals(state)
	for i in 0 .. cc_dir.len {
		v3_c_debug_dir_watched[i] = cc_dir[i]
	}
	v3_c_debug_dir_watched_len = cc_dir.len
	v3_c_debug_dir_watched_pid = os.getpid()
	v3_c_debug_dir_watched_tid = v_gettid()
	if !v3_c_debug_dir_hook_registered {
		v3_c_debug_dir_hook_registered = true
		at_exit(v3_give_back_c_debug_dir_at_exit) or {}
	}
}

// v3_c_debug_dir_on_the_build_thread says whether the caller is the thread that set the
// watched directory aside, which is the one that writes into it.
fn v3_c_debug_dir_on_the_build_thread() bool {
	return v_gettid() == v3_c_debug_dir_watched_tid
}

// v3_unwatch_c_debug_dir is called when nothing is set aside any more.
fn v3_unwatch_c_debug_dir() {
	v3_c_debug_dir_watched_len = 0
	v3_disarm_c_debug_dir_signals()
}

// v3_watched_c_debug_dir returns the directory the exit hook looks after, or '' for none.
fn v3_watched_c_debug_dir() string {
	if v3_c_debug_dir_watched_len == 0 {
		return ''
	}
	mut path := []u8{cap: v3_c_debug_dir_watched_len}
	for i in 0 .. v3_c_debug_dir_watched_len {
		path << v3_c_debug_dir_watched[i]
	}
	return path.bytestr()
}

// v3_give_back_c_debug_dir_at_exit runs when the process ends. A directory that is still set
// aside then belongs to the executable in place: no new one replaced it, in this process or in
// a build it started. A build that succeeded, or a failure that already went through
// cleanup_c_build_dir, has left nothing set aside, and nothing is done.
fn v3_give_back_c_debug_dir_at_exit() {
	// A forked child must not take the directory of the build that started it.
	if os.getpid() != v3_c_debug_dir_watched_pid {
		return
	}
	cc_dir := v3_watched_c_debug_dir()
	if cc_dir.len > 0 && v3_c_debug_dir_is_set_aside(cc_dir) {
		// cleanup_c_build_dir takes the directories for the build before it touches them
		// (see v3_begin_c_debug_dir_rollback): a signal in the middle of that waits and is
		// raised when the directory is back. It ends the watch itself once the directory
		// is back.
		cleanup_c_build_dir(cc_dir)
	}
	v3_unwatch_c_debug_dir()
}
