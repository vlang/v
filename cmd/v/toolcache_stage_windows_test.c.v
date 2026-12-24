// Copyright (c) 2019-2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
// vtest batch: allowed
module main

import os
import time

fn release_stage_test_handle(handle voidptr) {
	time.sleep(500 * time.millisecond)
	C.v_toolcache_close_handle(handle)
}

fn test_remove_tool_stage_dir_retries_a_windows_sharing_violation() ! {
	root := os.join_path(os.vtmp_dir(), 'v_tool_stage_cleanup_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	stage := create_tool_cache_stage_dir(root)!
	binary := os.join_path(stage, 'v3_ownership.exe')
	os.write_file(binary, 'temporary compiler')!
	// Simulate a scanner retaining a handle to the compiler after it exits.
	// In particular, omit FILE_SHARE_DELETE so the first removal must fail.
	w_path := binary.to_wide()
	handle := C.v_toolcache_create_file_w(w_path, toolcache_windows_generic_read,
		toolcache_windows_file_share_read_write, toolcache_windows_open_existing,
		toolcache_windows_file_attribute_normal)
	unsafe { free(voidptr(w_path)) }
	assert handle != voidptr(-1)
	mut removed_while_open := true
	os.rm(binary) or { removed_while_open = false }
	// Close the handle before asserting so failures cannot leave a locked file.
	release := spawn release_stage_test_handle(handle)
	remove_tool_stage_dir(stage)
	release.wait()
	assert !removed_while_open, 'the open file must prevent deletion'
	assert os.ls(root)! == [], 'the stage must be removed before cleanup returns'
}
