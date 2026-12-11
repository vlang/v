// vtest vflags: -gc none -d track_heap -nocache
// On Windows `os.cp` converts both paths to UTF-16 buffers for `CopyFile`. Without a collector a
// buffer that is not freed stays allocated, so the test counts the live blocks of the size each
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

// live_after_cp watches the buffers of `text`, copies `src` into the directory `dst` `calls`
// times, checks each copy succeeds exactly when `ok` says so, and returns how many of those
// blocks are still allocated.
fn live_after_cp(text string, src string, dst string, ok bool) int {
	C.rename_heap_watch_text(&char(text.str), wide_size(text))
	for _ in 0 .. calls {
		os.cp(src, dst) or {
			assert !ok, err.msg()
			continue
		}
		assert ok, 'cp of ${src} succeeded'
	}
	return C.rename_heap_live_count()
}

fn test_cp_frees_the_buffers_of_both_paths() ! {
	folder := os.join_path(os.vtmp_dir(), 'cp_allocations_${os.getpid()}')
	os.mkdir_all(folder)!
	defer { os.rmdir_all(folder) or {} }
	src := os.join_path(folder, 'a_regular_file_name')
	missing := os.join_path(folder, 'a_missing_path_with_a_long_name')
	// `dst` is a directory, so `cp` copies to `copy`: the buffer of `dst` itself belongs to
	// `os.is_dir`, which `cp` calls first, and the one counted here is only that of `copy`.
	dst := os.join_path(folder, 'into')
	copy := os.join_path(dst, 'a_regular_file_name')
	sizes := [wide_size(src), wide_size(missing), wide_size(dst), wide_size(copy)]
	for i, size in sizes {
		assert size !in sizes[i + 1..], 'two paths share the buffer size ${size}'
	}
	os.write_file(src, 'FILE')!
	os.mkdir(dst)!
	// The count sees a buffer: one `to_wide` of a path that long is one live block until freed.
	C.rename_heap_watch_text(&char(src.str), wide_size(src))
	probe := src.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	// A copy that succeeds, counted once on the source and once on the destination, and a copy
	// of a missing source, which reaches the error exit.
	live := [live_after_cp(src, src, dst, true), live_after_cp(copy, src, dst, true),
		live_after_cp(missing, missing, dst, false)]
	assert os.read_file(copy)! == 'FILE'
	assert live == [0, 0, 0], 'live buffers after: the source, the destination, a missing source'
}
