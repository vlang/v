module pg

// DB implements Drop so an owned handle shuts its pool down when it leaves
// ownership scope. It is a value type: take `&db` to share it.
pub struct DB implements Drop {
mut:
	pool &Pool = unsafe { nil }
}

// drop shuts the pool down. Idle connections are closed immediately and
// in-flight ones when they are released. `close()` is idempotent, so an
// explicit close before scope exit is safe.
fn (mut db DB) drop() {
	db.close() or {}
}
