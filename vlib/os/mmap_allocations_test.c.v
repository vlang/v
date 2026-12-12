// vtest vflags: -gc none -d track_heap -nocache
import os

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_live_count() int

fn test_mmap_release_frees_open_and_closed_wrappers() ! {
	dir := os.vtmp_dir()
	name := 'mmap_wrapper_${os.getpid()}.bin'
	path := os.join_path(dir, name)
	// Without a GC, the test owns its strings; free them after the file is removed.
	defer {
		unsafe {
			path.free()
			name.free()
			dir.free()
		}
	}
	defer { os.rm(path) or {} }
	C.rename_heap_watch(u64(sizeof(os.Mmap)))
	defer { C.rename_heap_watch(0) }
	for _ in 0 .. 32 {
		mut created := os.mmap_create(path, 4)!
		assert C.rename_heap_live_count() == 1
		assert created.len() == 4
		// release closes an open mapping and releases its separately allocated wrapper.
		unsafe { created.release() }
		assert C.rename_heap_live_count() == 0

		mut opened := os.mmap_open(path, .read_only)!
		assert C.rename_heap_live_count() == 1
		assert opened.len() == 4
		opened.close()
		opened.close()
		assert opened.len() == 0
		assert C.rename_heap_live_count() == 1
		// Closing twice keeps the wrapper valid until its terminal release.
		unsafe { opened.release() }
		assert C.rename_heap_live_count() == 0
	}
}

fn test_separately_constructed_mmap_can_be_closed() {
	mut empty := &os.Mmap{}
	empty.close()
	empty.close()
	assert empty.len() == 0
	// Without a GC, the test owns the wrapper; release() is only for mmap_open/mmap_create.
	unsafe { free(empty) }
}

fn test_mmap_open_releases_posix_metadata() ! {
	$if !windows {
		dir := os.vtmp_dir()
		name := 'mmap_metadata_${os.getpid()}.bin'
		path := os.join_path(dir, name)
		defer {
			unsafe {
				path.free()
				name.free()
				dir.free()
			}
		}
		os.write_file(path, 'descriptor size')!
		defer { os.rm(path) or {} }
		C.rename_heap_watch(u64(sizeof(C.stat)))
		defer { C.rename_heap_watch(0) }
		for _ in 0 .. 32 {
			mut mapping := os.mmap_open(path, .read_only)!
			assert mapping.len() == 15
			unsafe { mapping.release() }
			assert C.rename_heap_live_count() == 0
		}
	}
}
