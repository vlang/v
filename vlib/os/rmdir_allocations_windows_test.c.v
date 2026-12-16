// vtest vflags: -gc none -d track_heap -nocache
// On Windows `os.rmdir` converts its path to a UTF-16 buffer for `RemoveDirectory`. Without a
// collector a buffer that is not freed stays allocated, so the test counts the live blocks of the
// size that buffer has, `(len + 1) * 2` bytes, around many calls.
// A block counts only when it starts with the text that buffer holds, so a block of the same
// size that holds something else, such as an error message, is not counted.
import os

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_watch_text(ascii &char, size u64)
fn C.rename_heap_live_count() int

const calls = 100

// wide_size is the size of the UTF-16 buffer that `to_wide` allocates for the ASCII path `p`.
fn wide_size(p string) u64 {
	return u64((p.len + 1) * 2)
}

fn test_rmdir_frees_the_buffer_of_its_path() ! {
	folder := os.join_path(os.vtmp_dir(), 'rmdir_allocations_${os.getpid()}')
	os.mkdir_all(folder)!
	defer { os.rmdir_all(folder) or {} }
	// Every directory name has the same length, and the missing path another one.
	dirs := []string{len: calls, init: os.join_path(folder, 'dir_${index:03}')}
	missing := os.join_path(folder, 'a_missing_path_with_a_long_name')
	assert wide_size(dirs[0]) != wide_size(missing)
	// Made before the count starts: `os.mkdir` allocates a buffer of the same size.
	for d in dirs {
		os.mkdir(d)!
	}
	// The count sees a buffer: one `to_wide` of a path that long is one live block until freed.
	C.rename_heap_watch_text(&char(dirs[0].str), wide_size(dirs[0]))
	probe := dirs[0].to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	// An empty directory reaches the success exit, a missing path the error exit. Every directory
	// name starts with `prefix`.
	prefix := os.join_path(folder, 'dir_')
	C.rename_heap_watch_text(&char(prefix.str), wide_size(dirs[0]))
	for d in dirs {
		os.rmdir(d)!
	}
	removed := C.rename_heap_live_count()
	for d in dirs {
		assert !os.exists(d), d
	}
	C.rename_heap_watch_text(&char(missing.str), wide_size(missing))
	for _ in 0 .. calls {
		os.rmdir(missing) or { continue }
		assert false, 'rmdir of a missing path succeeded'
	}
	failed := C.rename_heap_live_count()
	assert [removed, failed] == [0, 0], 'live buffers after: removed directories, a missing path'
}
