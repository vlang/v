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
		if _ := connect_full(path, [.readwrite, .create], '') {
			assert false, 'opening with explicit flags should also fail'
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

fn test_reset_rolls_back_before_reuse() {
	mut db := connect(':memory:')!
	db.exec('create table t(x)')!
	db.begin()!
	db.exec('insert into t values (42)')!
	db.reset()!
	db.reset()!
	db.begin()!
	assert db.q_int('select count(*) from t')! == 0
	db.commit()!
	db.close()!
	db.reset() or { return }
	assert false
}
