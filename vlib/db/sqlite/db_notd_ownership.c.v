module sqlite

// DB represents a database connection. Call close when finished.
@[heap]
pub struct DB {
pub mut:
	is_open bool
mut:
	conn &C.sqlite3 = nil
}
