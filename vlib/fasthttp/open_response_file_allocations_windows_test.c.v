// vtest vflags: -gc none -d track_heap -nocache
// On Windows `IocpConn.open_response_file` converts the file path to a UTF-16 buffer for
// `CreateFileW`. Without a collector a buffer that is not freed stays allocated, so the test
// counts the live blocks of the size that buffer has, `(len + 1) * 2` bytes, around many calls.
// The method is called on a connection of its own; no server is started.
module fasthttp

import os

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_live_count() int

const heap_calls = 100

// wide_size is the size of the UTF-16 buffer that `to_wide` allocates for the ASCII path `p`.
fn wide_size(p string) u64 {
	return u64((p.len + 1) * 2)
}

fn test_open_response_file_frees_the_buffer_of_its_path() ! {
	folder := os.join_path(os.vtmp_dir(), 'open_response_file_allocations_${os.getpid()}')
	os.mkdir_all(folder)!
	defer { os.rmdir_all(folder) or {} }
	file := os.join_path(folder, 'a_response_file.txt')
	// A directory passes os.stat, then CreateFileW refuses it: the exit after the conversion.
	dir := os.join_path(folder, 'a_directory_given_as_a_response_file')
	assert wide_size(file) != wide_size(dir)
	os.write_file(file, 'body')!
	os.mkdir(dir)!
	mut conn := &IocpConn{
		server: unsafe { nil }
		fd:     iocp_invalid_socket
	}
	// The count sees a buffer: one `to_wide` of a path that long is one live block until freed.
	C.rename_heap_watch(wide_size(file))
	probe := file.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	C.rename_heap_watch(wide_size(file))
	for _ in 0 .. heap_calls {
		assert conn.open_response_file(file)
		assert conn.file_len == 4
		conn.close_response_file()
	}
	opened := C.rename_heap_live_count()
	C.rename_heap_watch(wide_size(dir))
	for _ in 0 .. heap_calls {
		assert !conn.open_response_file(dir)
		assert !conn.has_file
	}
	refused := C.rename_heap_live_count()
	assert [opened, refused] == [0, 0], 'live buffers after: a file, a directory'
}
