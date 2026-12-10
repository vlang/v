// vtest vflags: -gc none -d track_heap -nocache
// On Windows `File.reopen` converts its path and its mode to UTF-16 buffers for `_wfreopen`.
// Without a collector a buffer that is not freed stays allocated, so the test counts the live
// blocks of the size each buffer has, `(len + 1) * 2` bytes, around many calls.
import os

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_live_count() int

const calls = 100

const mode = 'rb'

// wide_size is the size of the UTF-16 buffer that `to_wide` allocates for the ASCII text `p`.
fn wide_size(p string) u64 {
	return u64((p.len + 1) * 2)
}

// live_after_reopen counts the live blocks of `size` bytes after `calls` reopens of `path`.
fn live_after_reopen(path string, size u64) int {
	mut f := os.open_file(path, 'r') or { panic(err) }
	defer { f.close() }
	C.rename_heap_watch(size)
	for _ in 0 .. calls {
		f.reopen(path, mode) or { panic(err) }
	}
	return C.rename_heap_live_count()
}

fn test_reopen_frees_the_buffers_of_its_path_and_mode() ! {
	folder := os.join_path(os.vtmp_dir(), 'reopen_allocations_${os.getpid()}')
	os.mkdir_all(folder)!
	defer { os.rmdir_all(folder) or {} }
	file := os.join_path(folder, 'a_regular_file_name')
	os.write_file(file, 'FILE CONTENT')!
	assert wide_size(file) != wide_size(mode)
	// The count sees a buffer: one `to_wide` of a text that long is one live block until freed.
	C.rename_heap_watch(wide_size(mode))
	probe := mode.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	path_live := live_after_reopen(file, wide_size(file))
	mode_live := live_after_reopen(file, wide_size(mode))
	// A missing path reaches the exit where `_wfreopen` fails. It closes the stream it was given.
	missing := os.join_path(folder, 'a_missing_path_with_a_long_name')
	C.rename_heap_watch(wide_size(missing))
	mut failures := 0
	for _ in 0 .. calls {
		mut f := os.open_file(file, 'r')!
		f.reopen(missing, mode) or { failures++ }
	}
	failed := C.rename_heap_live_count()
	assert failures == calls
	assert [path_live, mode_live, failed] == [0, 0, 0], 'live buffers after: path, mode, a missing path'
}
