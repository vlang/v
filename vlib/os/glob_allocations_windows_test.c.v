// vtest vflags: -gc none -d track_heap -nocache
// On Windows `os.glob` converts each pattern to a UTF-16 buffer for `FindFirstFile`. Without a
// collector a buffer that is not freed stays allocated, so the test counts the live blocks of the
// size that buffer has, `(len + 1) * 2` bytes, around many calls.
// A block counts only when it starts with the text that buffer holds, so a block of the same
// size that holds something else, such as an error message, is not counted.
import os

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"
#define v_os_glob_test_handle_count(address, process, count) (((BOOL (WINAPI *)(HANDLE, PDWORD))(address))((process), (count)))

fn C.rename_heap_watch(size u64)
fn C.rename_heap_watch_text(ascii &char, size u64)
fn C.rename_heap_live_count() int
fn C.v_os_glob_test_handle_count(address voidptr, process voidptr, count &C.DWORD) i32

const calls = 100

// glob_test_handles is the number of handles this process holds.
fn glob_test_handles() int {
	// The bundled TCC import library omits GetProcessHandleCount, so it is looked up by name,
	// as in walk_windows_test.c.v.
	kernel32 := C.GetModuleHandleA(c'kernel32.dll')
	assert kernel32 != 0
	address := C.GetProcAddress(kernel32, c'GetProcessHandleCount')
	assert address != unsafe { nil }
	mut count := C.DWORD(0)
	assert C.v_os_glob_test_handle_count(address, C.GetCurrentProcess(), &count) != 0
	return int(count)
}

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

// `os.glob` opens a search with `FindFirstFile`. A search that is not closed again keeps a handle
// open for the life of the process, and the paths it returns do not show it.
fn test_glob_closes_its_search_handle() ! {
	folder := os.join_path(os.vtmp_dir(), 'glob_handles_${os.getpid()}')
	os.mkdir_all(folder)!
	defer { os.rmdir_all(folder) or {} }
	os.write_file(os.join_path(folder, 'a_regular_file_name.txt'), 'FILE CONTENT')!
	matching := os.join_path(folder, '*.txt')
	// One glob first, so that whatever the first use of anything opens is open already.
	os.glob(matching)!
	before := glob_test_handles()
	for _ in 0 .. calls {
		found := os.glob(matching)!
		assert found.len == 1
	}
	// A search left open for each call would add `calls` handles.
	grown := glob_test_handles() - before
	assert grown < calls / 2, 'the process holds ${grown} more handles after ${calls} globs'
}
