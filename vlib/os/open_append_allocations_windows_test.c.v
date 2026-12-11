// vtest vflags: -gc none -d track_heap -nocache
// On Windows `os.open_append` converts its path and its mode to UTF-16 buffers for `_wfopen`.
// Without a collector a buffer that is not freed stays allocated, so the test counts the live
// blocks of the size each buffer has, `(len + 1) * 2` bytes, around many calls.
// A block counts only when it starts with the text that buffer holds, so a block of the same
// size that holds something else, such as an error message, is not counted.
import os

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_watch_text(ascii &char, size u64)
fn C.rename_heap_live_count() int

const calls = 100

// wide_size is the size of the UTF-16 buffer that `to_wide` allocates for the ASCII text `s`.
fn wide_size(s string) u64 {
	return u64((s.len + 1) * 2)
}

// live_after_open_append watches blocks of `size` bytes that start with `text`, calls
// `os.open_append` on each of `paths` in turn, `calls` calls in all, closing each file, and
// returns how many of those blocks are still allocated. A path in a missing folder must fail with
// ENOENT.
fn live_after_open_append(text string, size u64, paths []string, ok bool) int {
	C.rename_heap_watch_text(&char(text.str), size)
	for i in 0 .. calls {
		mut f := os.open_append(paths[i % paths.len]) or {
			assert !ok, err.msg()
			assert err.code() == 2, err.msg()
			continue
		}
		assert ok, 'open_append of ${paths[i % paths.len]} succeeded'
		f.close()
	}
	return C.rename_heap_live_count()
}

fn test_open_append_frees_the_buffers_of_its_path_and_mode() ! {
	folder := os.join_path(os.vtmp_dir(), 'open_append_allocations_${os.getpid()}')
	os.mkdir_all(folder)!
	defer { os.rmdir_all(folder) or {} }
	// Each row has its own path length, and the mode `ab` another one.
	existing := os.join_path(folder, 'a_regular_file_name')
	new_files := []string{len: calls, init: os.join_path(folder, 'new_${index:03}')}
	missing := os.join_path(folder, 'a_missing_folder', 'a_file')
	sizes := [wide_size(existing), wide_size(new_files[0]), wide_size(missing), wide_size('ab')]
	for i, size in sizes {
		assert size !in sizes[i + 1..], 'two texts share the buffer size ${size}'
	}
	os.write_file(existing, 'FILE')!
	// The count sees a buffer: one `to_wide` of a path that long is one live block until freed.
	C.rename_heap_watch_text(&char(existing.str), wide_size(existing))
	probe := existing.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	// An existing file, a file `open_append` creates and a path in a missing folder, each counted
	// on the path and on the mode. The new files are removed between the two counts.
	mut live := [
		live_after_open_append(existing, wide_size(existing), [existing], true),
		live_after_open_append('ab', wide_size('ab'), [existing], true),
	]
	live << live_after_open_append(os.join_path(folder, 'new_'), wide_size(new_files[0]),
		new_files, true)
	for p in new_files {
		os.rm(p)!
	}
	live << live_after_open_append('ab', wide_size('ab'), new_files, true)
	live << live_after_open_append(missing, wide_size(missing), [missing], false)
	live << live_after_open_append('ab', wide_size('ab'), [missing], false)
	assert live == [0, 0, 0, 0, 0, 0], 'live buffers after: an existing file (path, mode), a new file (path, mode), a missing folder (path, mode)'
}
