module mysql

// DB implements Drop so an owned handle closes its native connection and
// releases the shared connection state when it leaves ownership scope.
pub struct DB implements Drop {
mut:
	conn  &C.MYSQL         = nil
	state &ConnectionState = nil
}

// drop releases the libmysqlclient connection and the connection state that
// `connect()` allocated for this handle. `close()` is idempotent, so an
// explicit close before scope exit is safe.
fn (mut db DB) drop() {
	db.close() or {}
	if !isnil(db.state) {
		db.state.mutex.destroy()
		unsafe {
			free(db.state.mutex)
			free(db.state)
		}
		db.state = unsafe { nil }
	}
}
