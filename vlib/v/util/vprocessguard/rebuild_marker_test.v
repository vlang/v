module vprocessguard

import os

fn test_rebuild_marker_bookkeeping() {
	old := os.getenv_opt(rebuild_marker_env) or { '' }
	defer {
		if old == '' {
			os.unsetenv(rebuild_marker_env)
		} else {
			os.setenv(rebuild_marker_env, old, true)
		}
	}
	marker := os.join_path(os.vtmp_dir(), 'vup_rebuild_${os.getpid()}.marker')
	os.rm(marker) or {}
	defer {
		os.rm(marker) or {}
	}
	// No marker configured: every call is a no-op.
	os.unsetenv(rebuild_marker_env)
	request_rebuild()
	assert !pending_rebuild()
	clear_rebuild()
	// A blank marker is as good as none.
	os.setenv(rebuild_marker_env, '  ', true)
	request_rebuild()
	assert !pending_rebuild()
	// A real marker path records, reports and clears the request.
	os.setenv(rebuild_marker_env, marker, true)
	assert !pending_rebuild()
	request_rebuild()
	assert os.is_file(marker)
	assert pending_rebuild()
	clear_rebuild()
	assert !os.exists(marker)
	assert !pending_rebuild()
}

fn test_discover_cache_is_empty_without_a_guard() {
	assert discover_cache(Options{ skip_check: true }).len == 0
}
