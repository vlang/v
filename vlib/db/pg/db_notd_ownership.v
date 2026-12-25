module pg

// DB is a thread-safe handle to a PostgreSQL database, backed by a pool of
// `Conn` objects. This non-ownership declaration has no destructor: call
// `close()` explicitly. Ownership builds use db_d_ownership.v instead.
pub struct DB {
mut:
	pool &Pool = unsafe { nil }
}
