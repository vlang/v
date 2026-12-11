// vtest vflags: -gc none -d track_heap -nocache
// On Windows `os.is_dir` converts its path to a UTF-16 buffer for `GetFileAttributesW`. Without a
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

// live_after_is_dir watches the buffers of `p`, calls `os.is_dir(p)` `calls`
// times, checks each answer is `want` and returns how many of those blocks are still allocated.
fn live_after_is_dir(p string, want bool) int {
	C.rename_heap_watch_text(&char(p.str), wide_size(p))
	for _ in 0 .. calls {
		assert os.is_dir(p) == want, p
	}
	return C.rename_heap_live_count()
}

fn test_is_dir_frees_the_buffer_of_its_path() ! {
	folder := os.join_path(os.vtmp_dir(), 'is_dir_allocations_${os.getpid()}')
	os.mkdir_all(folder)!
	defer { os.rmdir_all(folder) or {} }
	// Each path has its own length, so each exit is counted on its own buffer size.
	dir := os.join_path(folder, 'a_directory')
	file := os.join_path(folder, 'a_regular_file_name')
	missing := os.join_path(folder, 'a_missing_path_with_a_long_name')
	junction := os.join_path(folder, 'a_junction_to_the_directory_xx')
	sizes := [wide_size(dir), wide_size(file), wide_size(missing), wide_size(junction)]
	for i, size in sizes {
		assert size !in sizes[i + 1..], 'two paths share the buffer size ${size}'
	}
	os.mkdir(dir)!
	os.write_file(file, 'FILE')!
	// A junction is a reparse point that needs no admin rights, unlike a symbolic link.
	res := os.exec(['cmd', '/c', 'mklink', '/J', junction, dir])
	assert res.exit_code == 0, res.output
	// Removed before the folder, so `rmdir_all` never meets the reparse point.
	defer { os.rmdir(junction) or {} }
	// The count sees a buffer: one `to_wide` of a path that long is one live block until freed.
	C.rename_heap_watch_text(&char(dir.str), wide_size(dir))
	probe := dir.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	// A directory, a file and a missing path reach the three exits of `os.is_dir`, and a junction
	// is a directory that is also a reparse point; one assert shows the count of each.
	live := [live_after_is_dir(dir, true), live_after_is_dir(file, false),
		live_after_is_dir(missing, false), live_after_is_dir(junction, true)]
	assert live == [0, 0, 0, 0], 'live buffers after: a directory, a regular file, a missing path, a junction'
}
