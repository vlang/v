module filelock

import os

#insert "@VEXEROOT/vlib/os/filelock/filelock_helpers.h"

fn C.unlink(&char) i32
fn C.open(&char, i32, ...int) i32
fn C.close(i32) i32
fn C.flock(i32, i32) i32
fn C.fstat(fd i32, buf &C.stat) i32
fn C.v_filelock_lock(i32, i32, i32, u64, u64) i32
fn C.v_filelock_unlock(i32, u64, u64) i32

// lock_matches_path reports whether the open descriptor still refers to the
// file that the path names. A lock held on an unlinked file does not protect
// the name once another process creates a new file there.
fn (l &FileLock) lock_matches_path(fd int) bool {
	if l.target != .sidecar {
		return true
	}
	by_path := os.stat(l.name) or { return false }
	mut by_fd := C.stat{}
	if C.fstat(fd, &by_fd) != 0 {
		return false
	}
	return u64(by_fd.st_dev) == by_path.dev && by_fd.st_ino == by_path.inode
}

fn (l &FileLock) open_lock() int {
	if l.target == .file {
		return open_existing_file(l.name, l.mode)
	}
	return open_lockfile(l.name)
}

fn open_lockfile(path string) int {
	mut fd := C.open(&char(path.str), C.O_CREAT | C.O_RDONLY, 0o644)
	if fd == -1 {
		fd = C.open(&char(path.str), C.O_RDONLY, 0)
	}
	return fd
}

fn open_existing_file(path string, mode LockMode) int {
	flags := if mode == .shared { C.O_RDONLY } else { C.O_RDWR }
	return C.open(&char(path.str), flags, 0)
}

fn (l &FileLock) lock_fd(fd int, immediate bool) bool {
	if l.target == .file {
		return C.v_filelock_lock(fd, int(l.mode == .exclusive), int(immediate), l.start, l.len) == 0
	}
	flags := if immediate { C.LOCK_EX | C.LOCK_NB } else { C.LOCK_EX }
	return C.flock(fd, flags) == 0
}

fn (mut l FileLock) close_lock() {
	if l.fd == -1 {
		return
	}
	fd := int(l.fd)
	if l.target == .file {
		C.v_filelock_unlock(fd, l.start, l.len)
		C.close(fd)
	} else {
		// Remove the name before closing, so a waiter cannot lock the old file
		// and later release into a name another process has reused.
		if l.lock_matches_path(fd) {
			C.unlink(&char(l.name.str))
		}
		C.close(fd)
	}
	l.fd = -1
}

// acquire blocks until the lock is acquired.
pub fn (mut l FileLock) acquire() ! {
	if l.fd != -1 {
		return error_with_code('lock already acquired by this instance', 1)
	}
	for {
		fd := l.open_lock()
		if fd == -1 {
			msg := if l.target == .file {
				'cannot open file ${l.name}'
			} else {
				'cannot create lock file ${l.name}'
			}
			return error_with_code(msg, -1)
		}
		if !l.lock_fd(fd, false) {
			C.close(fd)
			return error_with_code('cannot lock ${l.name}', -2)
		}
		if !l.lock_matches_path(fd) {
			C.close(fd)
			continue
		}
		l.fd = fd
		return
	}
}

// try_acquire tries to acquire the lock without blocking.
pub fn (mut l FileLock) try_acquire() bool {
	if l.fd != -1 {
		return true
	}
	for {
		fd := l.open_lock()
		if fd == -1 {
			return false
		}
		if !l.lock_fd(fd, true) {
			C.close(fd)
			return false
		}
		if !l.lock_matches_path(fd) {
			C.close(fd)
			continue
		}
		l.fd = fd
		return true
	}
}
