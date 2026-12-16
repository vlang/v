// vtest vflags: -gc none -d track_heap -nocache
// On Windows `os.truncate` converts its path to a UTF-16 buffer for `_wopen`. Without a collector a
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

fn test_truncate_frees_the_buffer_of_its_path() ! {
	folder := os.join_path(os.vtmp_dir(), 'truncate_allocations_${os.getpid()}')
	os.mkdir_all(folder)!
	defer { os.rmdir_all(folder) or {} }
	file := os.join_path(folder, 'a_regular_file_name')
	missing := os.join_path(folder, 'a_missing_path_with_a_long_name')
	assert wide_size(file) != wide_size(missing)
	os.write_file(file, 'FILE CONTENT')!
	// The count sees a buffer: one `to_wide` of a path that long is one live block until freed.
	C.rename_heap_watch_text(&char(file.str), wide_size(file))
	probe := file.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	// A file reaches the success exit, a missing path the exit where `_wopen` fails.
	C.rename_heap_watch_text(&char(file.str), wide_size(file))
	for _ in 0 .. calls {
		os.truncate(file, 4)!
	}
	truncated := C.rename_heap_live_count()
	assert os.file_size(file) == 4
	C.rename_heap_watch_text(&char(missing.str), wide_size(missing))
	mut codes := []int{}
	for _ in 0 .. calls {
		os.truncate(missing, 4) or {
			codes << err.code()
			continue
		}
		assert false, 'truncate of a missing path succeeded'
	}
	failed := C.rename_heap_live_count()
	// The error still carries the errno of `_wopen` (ENOENT), read after the buffer is freed.
	assert codes == []int{len: calls, init: 2}
	assert [truncated, failed] == [0, 0], 'live buffers after: a file, a missing path'
}
