// vtest vflags: -gc none -d track_heap -nocache
// The Windows tool cache converts paths and names to UTF-16 buffers for its C helpers. Without a
// collector a buffer that is not freed stays allocated, so each test counts the live blocks of the
// size that buffer has, `(len + 1) * 2` bytes, around many calls.
module main

import os
import os.filelock

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_live_count() int

const calls = 100

// wide_size is the size of the UTF-16 buffer that `to_wide` allocates for the ASCII text `s`.
fn wide_size(s string) u64 {
	return u64((s.len + 1) * 2)
}

fn allocations_test_dir(name string) !string {
	dir := os.join_path(os.vtmp_dir(), 'toolcache_allocations_${name}_${os.getpid()}')
	os.mkdir_all(dir)!
	return dir
}

fn test_tool_cache_searched_name_frees_the_buffers_of_the_path_and_the_name() ! {
	directory := allocations_test_dir('searched_name')!
	defer { os.rmdir_all(directory) or {} }
	os.mkdir(os.join_path(directory, 'projects'))!
	want := 'PROJECTS'
	path := os.join_path(directory, want)
	missing_want := 'absent_name'
	missing := os.join_path(directory, missing_want)
	assert wide_size(path) != wide_size(want)
	assert wide_size(missing) != wide_size(missing_want)
	// The count sees a buffer: one `to_wide` of a name that long is one live block until freed.
	C.rename_heap_watch(wide_size(want))
	probe := want.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	mut counts := []int{}
	// Each buffer at each exit: a name the folder lists, and one it does not.
	for size in [wide_size(path), wide_size(want)] {
		C.rename_heap_watch(size)
		for _ in 0 .. calls {
			assert tool_cache_searched_name(path, want)? == 'projects'
		}
		counts << C.rename_heap_live_count()
	}
	for size in [wide_size(missing), wide_size(missing_want)] {
		C.rename_heap_watch(size)
		for _ in 0 .. calls {
			tool_cache_searched_name(missing, missing_want) or { continue }
			assert false, 'a missing name was found'
		}
		counts << C.rename_heap_live_count()
	}
	assert counts == [0, 0, 0, 0], 'live buffers of the path and the name: found, then not found'
}

fn test_try_lock_frees_the_buffer_of_the_lock_path() ! {
	directory := allocations_test_dir('try_lock')!
	defer { os.rmdir_all(directory) or {} }
	dir := open_tool_cache_wipe_dir(directory)!
	name := 'a_lock_file.lock'
	path := os.join_path(directory, name)
	os.write_file(path, '')!
	// A lock that is taken and let go.
	C.rename_heap_watch(wide_size(path))
	for _ in 0 .. calls {
		mut held := dir.try_lock(name)
		assert held.state == .held
		held.release()
	}
	taken := C.rename_heap_live_count()
	// A lock that another handle holds.
	mut holder := filelock.new_file(path)
	assert holder.try_acquire()
	C.rename_heap_watch(wide_size(path))
	for _ in 0 .. calls {
		mut busy := dir.try_lock(name)
		assert busy.state == .busy
		busy.release()
	}
	refused := C.rename_heap_live_count()
	holder.release()
	// A lock file that cannot be opened to write, because it is read-only.
	os.chmod(path, 0o400)!
	defer { os.chmod(path, 0o600) or {} }
	C.rename_heap_watch(wide_size(path))
	for _ in 0 .. calls {
		unopenable := dir.try_lock(name)
		assert unopenable.state == .unopenable, unopenable.problem
	}
	unopened := C.rename_heap_live_count()
	assert [taken, refused, unopened] == [0, 0, 0], 'live buffers after: held, busy, cannot be opened'
}
