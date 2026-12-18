// vtest vflags: -gc none -d track_heap -nocache
// On Windows `os.ls` converts `<path>\*` to a UTF-16 buffer for `FindFirstFile`. Without a
// collector a buffer that is not freed stays allocated, so the test counts the live blocks of the
// size that buffer has, `(len + 1) * 2` bytes, around many calls.
// A block counts only when it starts with the text that buffer holds, so a block of the same
// size that holds something else, such as an error message, is not counted.
import os

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"
#define v_os_ls_test_handle_count(address, process, count) (((BOOL (WINAPI *)(HANDLE, PDWORD))(address))((process), (count)))

fn C.rename_heap_watch(size u64)
fn C.rename_heap_watch_text(ascii &char, size u64)
fn C.rename_heap_live_count() int
fn C.v_os_ls_test_handle_count(address voidptr, process voidptr, count &C.DWORD) i32
fn C.CreateDirectoryW(path &u16, attributes voidptr) bool

const calls = 100

// ls_test_handles is the number of handles this process holds.
fn ls_test_handles() int {
	// The bundled TCC import library omits GetProcessHandleCount, so it is looked up by name,
	// as in walk_windows_test.c.v.
	kernel32 := C.GetModuleHandleA(c'kernel32.dll')
	assert kernel32 != 0
	address := C.GetProcAddress(kernel32, c'GetProcessHandleCount')
	assert address != unsafe { nil }
	mut count := C.DWORD(0)
	assert C.v_os_ls_test_handle_count(address, C.GetCurrentProcess(), &count) != 0
	return int(count)
}

// wide_size is the size of the UTF-16 buffer that `to_wide` allocates for the ASCII path `p`.
fn wide_size(p string) u64 {
	return u64((p.len + 1) * 2)
}

// make_long_folder makes folders below `base` until the path has MAX_PATH or more units, and
// returns that path. Each is made through the extended-length form, which works whether or not
// long paths are enabled in the OS.
fn make_long_folder(base string) string {
	mut long := base
	for long.len < 270 {
		long = os.join_path(long, 'd'.repeat(50))
		make_extended_folder(long)
	}
	return long
}

// make_extended_folder makes the folder `path` through its extended-length form.
fn make_extended_folder(path string) {
	w := '\\\\?\\${path}'.to_wide()
	made := C.CreateDirectoryW(w, unsafe { nil })
	unsafe { free(w) }
	assert made, 'could not create ${path}'
}

fn test_ls_frees_the_buffer_of_its_pattern() ! {
	folder := os.join_path(os.vtmp_dir(), 'ls_allocations_${os.getpid()}')
	os.mkdir_all(folder)!
	defer { os.rmdir_all(folder) or {} }
	os.write_file(os.join_path(folder, 'a_regular_file_name'), 'FILE CONTENT')!
	pattern := '${folder}\\*'
	// The count sees a buffer: one `to_wide` of a pattern that long is one live block until freed.
	C.rename_heap_watch_text(&char(pattern.str), wide_size(pattern))
	probe := pattern.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	C.rename_heap_watch_text(&char(pattern.str), wide_size(pattern))
	for _ in 0 .. calls {
		names := os.ls(folder)!
		assert names == ['a_regular_file_name']
	}
	listed := C.rename_heap_live_count()
	// A folder whose entries nobody may list is still a folder, so it reaches the exit where
	// `FindFirstFile` fails (ERROR_ACCESS_DENIED). Its name has the length of `folder`.
	unlistable := folder[..folder.len - 1] + 'u'
	os.mkdir_all(unlistable)!
	defer { os.rmdir_all(unlistable) or {} }
	denied := os.exec(['icacls', unlistable, '/deny', '*S-1-1-0:(RD)'])
	assert denied.exit_code == 0, denied.output
	defer { os.exec(['icacls', unlistable, '/remove:d', '*S-1-1-0']) }
	assert os.is_dir(unlistable)
	unlistable_pattern := '${unlistable}\\*'
	C.rename_heap_watch_text(&char(unlistable_pattern.str), wide_size(unlistable_pattern))
	mut failures := 0
	for _ in 0 .. calls {
		os.ls(unlistable) or {
			assert err.code() == 5, err.msg()
			failures++
			continue
		}
	}
	failed := C.rename_heap_live_count()
	assert failures == calls
	assert [listed, failed] == [0, 0], 'live buffers after: a listed folder, an unlistable folder'
}

// When `FindFirstFile` fails on a pattern of MAX_PATH or more units, `os.ls` tries once more with
// the extended-length form `\\?\<path>\*`, a second UTF-16 buffer. A folder that long whose
// entries nobody may list fails both calls (ERROR_ACCESS_DENIED), also in a test build that is
// long-path aware, so the second buffer is made on every call.
fn test_ls_frees_the_buffer_of_its_long_path_retry() ! {
	base := os.join_path(os.vtmp_dir(), 'ls_retry_${os.getpid()}')
	os.mkdir_all(base)!
	defer { os.rmdir_all(base) or {} }
	long := make_long_folder(base)
	// The folder is denied through the extended-length form too.
	extended := '\\\\?\\${long}'
	denied := os.exec(['icacls', extended, '/deny', '*S-1-1-0:(RD)'])
	assert denied.exit_code == 0, denied.output
	defer { os.exec(['icacls', extended, '/remove:d', '*S-1-1-0']) }
	assert os.is_dir(long)
	pattern := '${long}\\*'
	retry_pattern := '\\\\?\\${long}\\*'
	mut failures := 0
	C.rename_heap_watch_text(&char(retry_pattern.str), wide_size(retry_pattern))
	for _ in 0 .. calls {
		os.ls(long) or {
			assert err.code() == 5, err.msg()
			failures++
			continue
		}
	}
	retried := C.rename_heap_live_count()
	C.rename_heap_watch_text(&char(pattern.str), wide_size(pattern))
	for _ in 0 .. calls {
		os.ls(long) or { continue }
	}
	first := C.rename_heap_live_count()
	assert failures == calls
	assert [first, retried] == [0, 0], 'live buffers after: the first pattern, the retry pattern'
}

// `os.ls` opens a search with `FindFirstFile`. A search that is not closed again keeps a handle
// open for the life of the process, and the names it returns do not show it.
fn test_ls_closes_its_search_handle() ! {
	folder := os.join_path(os.vtmp_dir(), 'ls_handles_${os.getpid()}')
	os.mkdir_all(folder)!
	defer { os.rmdir_all(folder) or {} }
	os.write_file(os.join_path(folder, 'a_regular_file_name'), 'FILE CONTENT')!
	// One listing first, so that whatever the first use of anything opens is open already.
	os.ls(folder)!
	before := ls_test_handles()
	for _ in 0 .. calls {
		names := os.ls(folder)!
		assert names == ['a_regular_file_name']
	}
	// A search left open for each call would add `calls` handles.
	grown := ls_test_handles() - before
	assert grown < calls / 2, 'the process holds ${grown} more handles after ${calls} listings'
}

// A test build is long-path aware, so where long paths are enabled in the OS the first
// `FindFirstFile` finds a folder of MAX_PATH or more units, and `os.ls` must not search again: the
// second search would replace the handle of the first, which then nobody closes. Where long paths
// are off, the first call fails and only the retry opens a search.
fn test_ls_closes_the_search_handle_of_a_long_path() ! {
	base := os.join_path(os.vtmp_dir(), 'ls_long_handles_${os.getpid()}')
	os.mkdir_all(base)!
	defer { os.rmdir_all(base) or {} }
	long := make_long_folder(base)
	make_extended_folder(os.join_path(long, 'an_entry'))
	// One listing first, as in the test above.
	os.ls(long)!
	before := ls_test_handles()
	for _ in 0 .. calls {
		names := os.ls(long)!
		assert names == ['an_entry']
	}
	grown := ls_test_handles() - before
	assert grown < calls / 2, 'the process holds ${grown} more handles after ${calls} listings'
}
