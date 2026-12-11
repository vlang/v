// vtest vflags: -gc none -d track_heap -nocache
// On Windows `os.ls` converts `<path>\*` to a UTF-16 buffer for `FindFirstFile`. Without a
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

fn test_ls_frees_the_buffer_of_its_pattern() ! {
	folder := os.join_path(os.vtmp_dir(), 'ls_allocations_${os.getpid()}')
	os.mkdir_all(folder)!
	defer { os.rmdir_all(folder) or {} }
	os.write_file(os.join_path(folder, 'a_regular_file_name'), 'FILE CONTENT')!
	pattern := '${folder}\\*'
	// The count sees a buffer: one `to_wide` of a pattern that long is one live block until freed.
	C.rename_heap_watch_text(&char(pattern.str), wide_size(pattern))
	probe := pattern.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	C.rename_heap_watch_text(&char(pattern.str), wide_size(pattern))
	for _ in 0 .. calls {
		names := os.ls(folder)!
		assert names == ['a_regular_file_name']
	}
	listed := C.rename_heap_live_count()
	assert listed == 0, 'live buffers after: a listed folder'
}
