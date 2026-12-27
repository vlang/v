// vtest build: present_sqlite3?
module sqlite

import os

fn test_connect_releases_partial_handles_after_open_errors() {
	root := os.join_path(os.vtmp_dir(), 'sqlite_failed_connect_${os.getpid()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'missing', 'database.db')
	// Warm up SQLite before measuring its outstanding allocations.
	mut before := i64(0)
	for i in 0 .. 5 {
		if _ := connect(path) {
			assert false, 'opening a database under a missing directory should fail'
		} else {
			assert err.code() == sqlite_cantopen
			assert err.msg().len > 0
		}
		if i == 0 {
			before = C.sqlite3_memory_used()
		}
	}
	assert C.sqlite3_memory_used() == before
}
