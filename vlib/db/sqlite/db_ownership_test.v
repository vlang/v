// vtest build: present_sqlite3?
// vtest ownership
// vtest vflags: -ownership -gc none
import db.sqlite
import os

fn test_scope_exit_releases_sqlite_lock() {
	path := os.join_path(os.vtmp_dir(), 'sqlite_drop_${os.getpid()}.db')

	{
		db := sqlite.connect(path)!
		assert db.exec_none('begin exclusive') == sqlite.sqlite_done
		assert db.exec_none('create table uncommitted (id integer)') == sqlite.sqlite_done
	}
	// Closing rolls back the schema change and releases the exclusive lock.
	mut next := sqlite.connect(path)!
	assert next.last_id() == 0
	assert next.exec_none('create table uncommitted (id integer)') == sqlite.sqlite_done
	next.close()!
	assert !next.is_open
	next.close()!
	os.rm(path)!
}
