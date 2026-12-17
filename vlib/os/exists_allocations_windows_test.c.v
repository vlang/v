// vtest vflags: -gc none -d track_heap -nocache
// On Windows `os.exists` converts its path to a UTF-16 buffer for `GetFileAttributesW`. Without a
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

// live_after_exists watches the buffers of `p`, calls `os.exists(p)` `calls`
// times, checks each answer is `want` and returns how many of those blocks are still allocated.
fn live_after_exists(p string, want bool) int {
	C.rename_heap_watch_text(&char(p.str), wide_size(p))
	for _ in 0 .. calls {
		assert os.exists(p) == want, p
	}
	return C.rename_heap_live_count()
}

fn test_exists_frees_the_buffer_of_its_path() ! {
	folder := os.join_path(os.vtmp_dir(), 'exists_allocations_${os.getpid()}')
	os.mkdir_all(folder)!
	defer { os.rmdir_all(folder) or {} }
	// Each path has its own length, so each row is counted on its own buffer size.
	dir := os.join_path(folder, 'a_directory')
	file := os.join_path(folder, 'a_regular_file_name')
	missing := os.join_path(folder, 'a_missing_path_with_a_long_name')
	sizes := [wide_size(dir), wide_size(file), wide_size(missing)]
	for i, size in sizes {
		assert size !in sizes[i + 1..], 'two paths share the buffer size ${size}'
	}
	os.mkdir(dir)!
	os.write_file(file, 'FILE')!
	// The count sees a buffer: one `to_wide` of a path that long is one live block until freed.
	C.rename_heap_watch_text(&char(dir.str), wide_size(dir))
	probe := dir.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	live := [live_after_exists(dir, true), live_after_exists(file, true),
		live_after_exists(missing, false)]
	assert live == [0, 0, 0], 'live buffers after: a directory, a regular file, a missing path'
}
