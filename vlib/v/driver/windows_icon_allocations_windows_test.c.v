// vtest vflags: -gc none -d track_heap -nocache
// On Windows `windows_executable_has_manifest` converts two paths to UTF-16 buffers: the given
// path for `GetFullPathNameW`, and its extended form `\\?\<absolute path>` for `LoadLibraryExW`.
// Without a collector a buffer that is not freed stays allocated, so the test counts the live
// blocks of the size each buffer has, `(len + 1) * 2` bytes, around many calls.
module driver

import os

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_live_count() int

const heap_calls = 100

// wide_size is the size of the UTF-16 buffer that `to_wide` allocates for the ASCII path `p`.
fn wide_size(p string) u64 {
	return u64((p.len + 1) * 2)
}

// live_after_calls counts the live blocks of `size` bytes left after many checks of `exe`.
fn live_after_calls(exe string, size u64, exists bool) int {
	C.rename_heap_watch(size)
	for _ in 0 .. heap_calls {
		has_manifest := windows_executable_has_manifest(exe) or {
			assert !exists, 'reading an existing executable failed: ${err}'
			// ERROR_FILE_NOT_FOUND: the free does not change the code in the message.
			assert err.msg().ends_with('(Windows error 2)'), err.msg()
			continue
		}
		assert exists
		_ = has_manifest
	}
	return C.rename_heap_live_count()
}

fn test_windows_executable_has_manifest_frees_both_path_buffers() {
	exe := os.executable()
	missing := os.join_path(os.real_path(os.vtmp_dir()),
		'windows_icon_allocations_a_missing_executable_with_a_long_name.exe')
	assert os.is_file(exe)
	assert !os.exists(missing)
	// Each failed check leaves its error message allocated, ``failed to read the resources of
	// `\\?\<path>` (Windows error 2)``, `len + 57` bytes for a path of `len` characters. Past 56
	// characters neither buffer, `(len + 1) * 2` or `(len + 5) * 2` bytes, has that size.
	assert missing.len > 56
	assert os.is_abs_path(exe) && !exe.starts_with('\\\\')
	extended_exe := '\\\\?\\' + exe
	extended_missing := '\\\\?\\' + missing
	// The count sees a buffer: one `to_wide` of a path that long is one live block until freed.
	C.rename_heap_watch(wide_size(exe))
	probe := exe.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	// The executable reaches the success exit, a missing file the exit after LoadLibraryExW fails.
	// Both buffers are made on both exits.
	given_exe := live_after_calls(exe, wide_size(exe), true)
	extended_exe_live := live_after_calls(exe, wide_size(extended_exe), true)
	given_missing := live_after_calls(missing, wide_size(missing), false)
	extended_missing_live := live_after_calls(missing, wide_size(extended_missing), false)
	assert [given_exe, extended_exe_live, given_missing, extended_missing_live] == [0, 0, 0, 0], 'live buffers after: given path of the executable, its extended path, given path of a missing file, its extended path'
}
