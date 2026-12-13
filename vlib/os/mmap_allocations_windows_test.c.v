// vtest vflags: -gc none -d track_heap -nocache
import os

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_live_count() int

fn test_mmap_releases_windows_path_buffers() ! {
	path := os.join_path(os.vtmp_dir(), 'mmap_wide_path_allocations_${os.getpid()}.bin')
	missing := path + '.missing'
	os.rm(missing) or {}
	defer { os.rm(path) or {} }
	defer { C.rename_heap_watch(0) }

	// ASCII paths use exactly (len + 1) * 2 bytes for their UTF-16 representation.
	C.rename_heap_watch(u64((path.len + 1) * 2))
	probe := path.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	for _ in 0 .. 32 {
		mut created := os.mmap_create(path, 4)!
		unsafe { created.release() }
		mut opened := os.mmap_open(path, .read_only)!
		unsafe { opened.release() }
		assert C.rename_heap_live_count() == 0
	}

	C.rename_heap_watch(u64((missing.len + 1) * 2))
	for _ in 0 .. 32 {
		os.mmap_open(missing, .read_only) or {
			assert os.is_not_exist(err)
			unsafe { err.free() }
			assert C.rename_heap_live_count() == 0
			continue
		}
		assert false, 'mapping a missing path must fail'
	}
}
