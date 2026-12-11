// vtest vflags: -gc none -d track_heap -nocache
// On Windows `os.chdir` converts its path to a UTF-16 buffer for `_wchdir`. Without a collector a
// buffer that is not freed stays allocated, so the test counts the live blocks of the size that
// buffer has, `(len + 1) * 2` bytes, around many calls.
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

fn test_chdir_frees_the_buffer_of_its_path() ! {
	original := os.getwd()
	folder := os.join_path(os.vtmp_dir(), 'chdir_allocations_${os.getpid()}')
	os.mkdir_all(folder)!
	defer { os.rmdir_all(folder) or {} }
	defer { os.chdir(original) or {} }
	dir := os.join_path(folder, 'a_directory')
	missing := os.join_path(folder, 'a_missing_path_with_a_long_name')
	assert wide_size(dir) != wide_size(missing)
	os.mkdir(dir)!
	// The count sees a buffer: one `to_wide` of a path that long is one live block until freed.
	C.rename_heap_watch_text(&char(dir.str), wide_size(dir))
	probe := dir.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	// A directory reaches the success exit, a missing path the error exit.
	C.rename_heap_watch_text(&char(dir.str), wide_size(dir))
	for _ in 0 .. calls {
		os.chdir(dir)!
	}
	entered := C.rename_heap_live_count()
	assert os.real_path(os.getwd()) == os.real_path(dir)
	C.rename_heap_watch_text(&char(missing.str), wide_size(missing))
	for _ in 0 .. calls {
		os.chdir(missing) or { continue }
		assert false, 'chdir to a missing path succeeded'
	}
	failed := C.rename_heap_live_count()
	assert [entered, failed] == [0, 0], 'live buffers after: a directory, a missing path'
}
