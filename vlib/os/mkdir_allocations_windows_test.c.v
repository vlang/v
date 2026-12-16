// vtest vflags: -gc none -d track_heap -nocache
// On Windows `os.mkdir` converts the absolute path to a UTF-16 buffer for `CreateDirectory`.
// Without a collector a buffer that is not freed stays allocated, so the test counts the live
// blocks of the size that buffer has, `(len + 1) * 2` bytes, around many calls.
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

fn test_mkdir_frees_the_buffer_of_its_path() ! {
	folder := os.real_path(os.join_path(os.vtmp_dir(), 'mkdir_allocations_${os.getpid()}'))
	os.mkdir_all(folder)!
	defer { os.rmdir_all(folder) or {} }
	first := os.join_path(folder, 'new_000')
	// The count sees a buffer: one `to_wide` of a path that long is one live block until freed.
	C.rename_heap_watch_text(&char(first.str), wide_size(first))
	probe := first.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	// New folders reach the exit where `CreateDirectory` succeeds, existing ones the one where it
	// fails. Every name has the length of `first` and starts with `prefix`.
	prefix := os.join_path(folder, 'new_')
	C.rename_heap_watch_text(&char(prefix.str), wide_size(first))
	for index in 0 .. calls {
		os.mkdir(os.join_path(folder, 'new_${index:03}'))!
	}
	created := C.rename_heap_live_count()
	C.rename_heap_watch_text(&char(prefix.str), wide_size(first))
	mut codes := []int{}
	for index in 0 .. calls {
		os.mkdir(os.join_path(folder, 'new_${index:03}')) or {
			codes << err.code()
			continue
		}
		assert false, 'mkdir of an existing folder succeeded'
	}
	failed := C.rename_heap_live_count()
	// The error still carries the code `CreateDirectory` set (ERROR_ALREADY_EXISTS).
	assert codes == []int{len: calls, init: 183}
	assert [created, failed] == [0, 0], 'live buffers after: new folders, existing folders'
}
