// vtest vflags: -gc none -d track_heap -nocache
// On Windows `kind_of_existing_path` converts its path to a UTF-16 buffer for
// `GetFileAttributesW`. Without a collector a buffer that is not freed stays allocated, so the test
// counts the live blocks of the size that buffer has, `(len + 1) * 2` bytes, around many calls.
// A block counts only when it starts with the text that buffer holds, so a block of the same
// size that holds something else, such as an error message, is not counted.
// It is in `module os` because `kind_of_existing_path` is private.
module os

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_watch_text(ascii &char, size u64)
fn C.rename_heap_live_count() int

const kind_calls = 100

// kind_wide_size is the size of the UTF-16 buffer that `to_wide` allocates for the ASCII path `p`.
fn kind_wide_size(p string) u64 {
	return u64((p.len + 1) * 2)
}

// live_after_kind watches the buffers of `p`, calls `kind_of_existing_path(p)`
// `kind_calls` times, checks its `is_dir` and `is_link` are `want_dir` and `want_link`, and returns
// how many of those blocks are still allocated.
fn live_after_kind(p string, want_dir bool, want_link bool) int {
	C.rename_heap_watch_text(&char(p.str), kind_wide_size(p))
	for _ in 0 .. kind_calls {
		kind := kind_of_existing_path(p)
		assert kind.is_dir == want_dir, p
		assert kind.is_link == want_link, p
	}
	return C.rename_heap_live_count()
}

fn test_kind_of_existing_path_frees_the_buffer_of_its_path() ! {
	folder := join_path(vtmp_dir(), 'kind_of_existing_path_allocations_${getpid()}')
	mkdir_all(folder)!
	defer { rmdir_all(folder) or {} }
	// Each path has its own length, so each kind of path is counted on its own buffer size.
	dir := join_path(folder, 'a_directory')
	file := join_path(folder, 'a_regular_file_name')
	missing := join_path(folder, 'a_missing_path_with_a_long_name')
	junction := join_path(folder, 'a_junction_to_the_directory_xx')
	sizes := [kind_wide_size(dir), kind_wide_size(file), kind_wide_size(missing),
		kind_wide_size(junction)]
	for i, size in sizes {
		assert size !in sizes[i + 1..], 'two paths share the buffer size ${size}'
	}
	mkdir(dir)!
	write_file(file, 'FILE')!
	// A junction is a reparse point that needs no admin rights, unlike a symbolic link.
	res := exec(['cmd', '/c', 'mklink', '/J', junction, dir])
	assert res.exit_code == 0, res.output
	// Removed before the folder, so `rmdir_all` never meets the reparse point.
	defer { rmdir(junction) or {} }
	// The count sees a buffer: one `to_wide` of a path that long is one live block until freed.
	C.rename_heap_watch_text(&char(dir.str), kind_wide_size(dir))
	probe := dir.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	// One assert shows the count after each kind of path.
	live := [live_after_kind(dir, true, false), live_after_kind(file, false, false),
		live_after_kind(missing, false, false), live_after_kind(junction, true, true)]
	assert live == [0, 0, 0, 0], 'live buffers after: a directory, a regular file, a missing path, a junction'
}
