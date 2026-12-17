// vtest vflags: -gc none -d track_heap -nocache
// On Windows a path with a device prefix (`\\?\`, `\\.\`) is resolved without losing the prefix, and
// each step converts it to a UTF-16 buffer. Without a collector a buffer that is not freed stays
// allocated, so the test counts the live blocks of the size that buffer has, around many calls.
// A block counts only when it starts with the text that buffer holds.
// `is_executable` resolves a path whose name has no extension.
import os

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch_text(ascii &char, size u64)
fn C.rename_heap_live_count() int

const calls = 20

// wide_size is the size of the UTF-16 buffer that `to_wide` allocates for the ASCII path `p`.
fn wide_size(p string) u64 {
	return u64((p.len + 1) * 2)
}

// live_after_resolving counts the buffers of `path` that are left after `calls` calls.
fn live_after_resolving(path string) int {
	// The table compares 1024 characters at most.
	start := path#[..1000]
	C.rename_heap_watch_text(&char(start.str), wide_size(path))
	for _ in 0 .. calls {
		assert !os.is_executable(path), path
	}
	return C.rename_heap_live_count()
}

fn test_a_path_with_a_prefix_leaves_no_buffer() ! {
	// real_path gives the long name of a short one (`C:\Users\RUNNER~1`), which the final path has.
	folder := os.join_path(os.real_path(os.vtmp_dir()), 'device_prefix_allocations_${os.getpid()}')
	os.mkdir_all(folder)!
	defer { os.rmdir_all('\\\\?\\${folder}') or {} }
	// The count sees a buffer: one `to_wide` of a path that long is one live block until freed.
	C.rename_heap_watch_text(&char(folder.str), wide_size(folder))
	probe := folder.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	os.write_file(os.join_path(folder, 'a_file'), '')!
	// A name over 4096 characters does not fit the buffer on the stack.
	mut long := '\\\\?\\${folder}'
	for long.len <= os.max_path_len {
		long += '\\' + 'd'.repeat(200)
		os.mkdir(long)!
	}
	live := [live_after_resolving('\\\\?\\${folder}\\a_file'),
		live_after_resolving('\\\\.\\${folder}\\a_file'), live_after_resolving(long)]
	assert live == [0, 0, 0], 'live buffers after: a file, a file after `\\\\.\\`, a long path'
}
