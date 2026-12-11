// vtest vflags: -gc none -d track_heap -nocache
// On Windows `os.glob` converts each pattern to a UTF-16 buffer for `FindFirstFile`. Without a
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

fn test_glob_frees_the_buffer_of_its_pattern() ! {
	folder := os.join_path(os.vtmp_dir(), 'glob_allocations_${os.getpid()}')
	os.mkdir_all(folder)!
	defer { os.rmdir_all(folder) or {} }
	os.write_file(os.join_path(folder, 'a_regular_file_name.txt'), 'FILE CONTENT')!
	matching := os.join_path(folder, '*.txt')
	missing := os.join_path(folder, 'a_missing_folder', '*.txt')
	assert wide_size(matching) != wide_size(missing)
	// The count sees a buffer: one `to_wide` of a pattern that long is one live block until freed.
	C.rename_heap_watch_text(&char(matching.str), wide_size(matching))
	probe := matching.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	// A pattern that matches reaches the listing, one in a missing folder the exit where
	// `FindFirstFile` fails.
	C.rename_heap_watch_text(&char(matching.str), wide_size(matching))
	for _ in 0 .. calls {
		found := os.glob(matching)!
		assert found.len == 1
	}
	matched := C.rename_heap_live_count()
	C.rename_heap_watch_text(&char(missing.str), wide_size(missing))
	mut failures := 0
	for _ in 0 .. calls {
		os.glob(missing) or {
			failures++
			continue
		}
	}
	failed := C.rename_heap_live_count()
	assert failures == calls
	assert [matched, failed] == [0, 0], 'live buffers after: a matching pattern, a missing folder'
}
