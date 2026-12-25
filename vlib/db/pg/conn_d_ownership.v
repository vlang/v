module pg

import time

// Conn is a single libpq connection. It is NOT safe for concurrent use by
// multiple V threads (libpq enforces serial use of `PGconn*`). Use it pinned
// for operations that require a specific connection (LISTEN/NOTIFY, prepared
// statements scoped to the session, manual transactions). For pooled,
// thread-safe access prefer `DB`, which checks out a Conn per call.
// Under ownership it implements Drop, so an owned handle closes at scope exit.
@[heap]
pub struct Conn implements Drop {
mut:
	conn       voidptr = unsafe { nil }
	pool       &Pool   = unsafe { nil }
	created_at time.Time
	bad        bool
}

// drop releases the connection: it returns a pooled conn to its pool, or
// closes a direct connection physically. `close()` is idempotent, so an
// explicit close before scope exit is safe.
fn (mut c Conn) drop() {
	c.close() or {}
}
