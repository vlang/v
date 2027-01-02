// vtest vflags: -enable-globals
module profiler

import os
import time

// A snapshot must round-trip file paths that contain commas: the record format
// puts the path last and the reader rejoins the trailing fields, so a comma in
// the path can no longer be mistaken for extra columns.
fn test_snapshot_roundtrips_file_paths_with_commas() {
	init_profiler_state()
	profiler_enable()
	reset()

	// Record an allocation whose source path contains commas.
	ptr := profiler_alloc_with_location(64, '/tmp/weird,path/with,commas.v', 42)
	assert ptr != unsafe { nil }
	// The block comes from C.malloc, outside the GC heap; release it after the snapshot.
	defer {
		profiler_free(ptr, unsafe { nil })
	}

	path := os.join_path(os.temp_dir(),
		'v_profiler_ipc_test_${os.getpid()}_${time.sys_mono_now()}.dat')
	defer {
		os.rm(path) or {}
	}
	write_snapshot_to(path)

	snap := read_snapshot_from(path) or {
		assert false, 'snapshot did not parse'
		return
	}
	assert snap.allocs.len >= 1
	last := snap.allocs[snap.allocs.len - 1]
	assert last.file == '/tmp/weird,path/with,commas.v'
	assert last.line == 42
	assert last.size == 64
}

fn test_profiler_default_path_is_user_private() {
	assert os.dir(profiler_data_path) != os.temp_dir()
	assert os.base(profiler_data_path) == 'v_profiler.dat'
}

fn test_profiler_snapshot_rejects_symlink_targets() {
	dir := os.join_path(os.temp_dir(), 'v_profiler_symlink_test_${os.getpid()}_${time.sys_mono_now()}')
	os.mkdir_all(dir, mode: 0o700) or { return }
	defer {
		os.rmdir_all(dir) or {}
	}
	target := os.join_path(dir, 'victim.dat')
	link := os.join_path(dir, 'link.dat')
	os.write_file(target, 'DO_NOT_TOUCH') or { return }
	os.symlink(target, link) or {
		// Creating symlinks requires elevated privileges on some Windows hosts.
		return
	}
	assert read_snapshot_from(link) == none
	write_snapshot_to(link)
	assert os.read_file(target) or { '' } == 'DO_NOT_TOUCH'
}

// init_profiler_state must be idempotent: repeated calls keep the same mutex and
// do not wipe state out from under an active profiling session.
fn test_init_profiler_state_is_idempotent() {
	init_profiler_state()
	mu_before := voidptr(get_state().mu)
	init_profiler_state()
	init_profiler_state()
	assert voidptr(get_state().mu) == mu_before
}
