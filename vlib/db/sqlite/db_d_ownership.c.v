module sqlite

// DB owns a connection in ownership builds. Its ORM drop(table) method
// remains independent of the native connection's destructor.
@[heap]
pub struct DB {
	ConnectionHandle
pub mut:
	is_open bool
}

struct ConnectionHandle implements Drop {
mut:
	conn &C.sqlite3 = nil
}

fn C.sqlite3_close_v2(&C.sqlite3) i32

// drop schedules the connection for release once all statements are finalized.
fn (mut handle ConnectionHandle) drop() {
	if !isnil(handle.conn) {
		C.sqlite3_close_v2(handle.conn)
		handle.conn = unsafe { nil }
	}
}
