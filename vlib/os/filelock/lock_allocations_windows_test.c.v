// vtest vflags: -gc none -d track_heap -nocache
// On Windows a `filelock.FileLock` converts the path of its lock file, or of the file it locks, to
// a UTF-16 buffer for `CreateFileW` and `DeleteFileW`. Without a collector a buffer that is not
// freed stays allocated, so the test counts the live blocks of the size that buffer has,
// `(len + 1) * 2` bytes, around many calls.
// A block counts only when it starts with the text that buffer holds, so a block of the same
// size that holds something else, such as an error message, is not counted.
import os
import os.filelock

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_watch_text(ascii &char, size u64)
fn C.rename_heap_live_count() int

const calls = 100

// wide_size is the size of the UTF-16 buffer that `to_wide` allocates for the ASCII path `p`.
fn wide_size(p string) u64 {
	return u64((p.len + 1) * 2)
}

fn test_a_lock_file_frees_the_buffers_of_its_path() ! {
	folder := os.join_path(os.vtmp_dir(), 'filelock_allocations_${os.getpid()}')
	os.mkdir_all(folder)!
	defer { os.rmdir_all(folder) or {} }
	lock_path := os.join_path(folder, 'a_lock_file_name.lock')
	// The count sees a buffer: one `to_wide` of a path that long is one live block until freed.
	C.rename_heap_watch_text(&char(lock_path.str), wide_size(lock_path))
	probe := lock_path.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	// Acquiring opens the lock file (`open_lockfile`), releasing deletes it (`close_lock`).
	mut l := filelock.new(lock_path)
	C.rename_heap_watch_text(&char(lock_path.str), wide_size(lock_path))
	for _ in 0 .. calls {
		l.acquire()!
		assert l.release()
	}
	cycled := C.rename_heap_live_count()
	assert !os.exists(lock_path)
	// A lock file in a missing folder reaches the exit where `CreateFileW` fails.
	missing := os.join_path(folder, 'a_missing_folder', 'a_lock_file_name.lock')
	mut m := filelock.new(missing)
	C.rename_heap_watch_text(&char(missing.str), wide_size(missing))
	mut failures := 0
	for _ in 0 .. calls {
		m.acquire() or {
			failures++
			continue
		}
		assert false, 'a lock file in a missing folder was created'
	}
	failed := C.rename_heap_live_count()
	assert failures == calls
	assert [cycled, failed] == [0, 0], 'live buffers after: acquire and release, a missing folder'
}

fn test_a_file_lock_frees_the_buffer_of_its_path() ! {
	folder := os.join_path(os.vtmp_dir(), 'filelock_file_allocations_${os.getpid()}')
	os.mkdir_all(folder)!
	defer { os.rmdir_all(folder) or {} }
	file := os.join_path(folder, 'a_regular_file_name')
	os.write_file(file, 'FILE CONTENT')!
	// Acquiring a lock on an existing file opens it (`open_existing_file`); releasing keeps it.
	mut l := filelock.new_file(file)
	C.rename_heap_watch_text(&char(file.str), wide_size(file))
	for _ in 0 .. calls {
		l.acquire()!
		assert l.release()
	}
	cycled := C.rename_heap_live_count()
	assert os.exists(file)
	missing := os.join_path(folder, 'a_missing_file_with_a_long_name')
	mut m := filelock.new_file(missing)
	C.rename_heap_watch_text(&char(missing.str), wide_size(missing))
	mut failures := 0
	for _ in 0 .. calls {
		m.acquire() or {
			failures++
			continue
		}
		assert false, 'a lock on a missing file was acquired'
	}
	failed := C.rename_heap_live_count()
	assert failures == calls
	assert [cycled, failed] == [0, 0], 'live buffers after: acquire and release, a missing file'
}
