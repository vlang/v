module db

import sync

// PreparedStmt is one driver statement prepared on a single physical connection.
// Drivers implement it together with PrepareDriver; callers normally use Stmt.
pub interface PreparedStmt {
mut:
	exec(params []string) ![]DriverRow
	exec_one(params []string) !DriverRow
	close() !
}

// PrepareDriver optionally prepares reusable statements on a Driver's physical
// connection. Drivers without this interface use exec_param_many for Stmt
// operations, so Stmt still works across pooled connections without preparing.
// reset() must keep prepared statements valid; the pool reuses handles across
// checkouts and releases them through PreparedStmt.close instead.
pub interface PrepareDriver {
	Driver
mut:
	prepare(query string) !PreparedStmt
}

@[heap]
struct SlotEntry {
mut:
	stmt_id  u64
	prepared PreparedStmt
}

// SlotState is shared by every checkout of one physical pooled connection.
// It owns the prepared statements so discarding the connection releases them
// before the driver closes it.
@[heap]
struct SlotState {
mut:
	mu      &sync.Mutex           = sync.new_mutex()
	entries map[string]&SlotEntry = map[string]&SlotEntry{}
	closed  bool
}

fn stmt_entry_key(stmt_id u64, query string) string {
	return '${stmt_id}|${query}'
}

fn (mut slot SlotState) close_entries_for(stmt_id u64) []string {
	slot.mu.lock()
	mut keys := []string{}
	for key, entry in slot.entries {
		if entry.stmt_id == stmt_id {
			keys << key
		}
	}
	mut closing := []PreparedStmt{cap: keys.len}
	for key in keys {
		entry := slot.entries[key] or { continue }
		closing << entry.prepared
		slot.entries.delete(key)
	}
	slot.mu.unlock()
	mut errors := []string{}
	for i in 0 .. closing.len {
		mut prepared := closing[i]
		prepared.close() or { errors << err.msg() }
	}
	return errors
}

fn (mut slot SlotState) close_all() {
	slot.mu.lock()
	if slot.closed {
		slot.mu.unlock()
		return
	}
	slot.closed = true
	mut closing := []PreparedStmt{cap: slot.entries.len}
	for _, entry in slot.entries {
		closing << entry.prepared
	}
	slot.entries = map[string]&SlotEntry{}
	slot.mu.unlock()
	for i in 0 .. closing.len {
		mut prepared := closing[i]
		prepared.close() or {}
	}
}

// Stmt is a prepared statement shared by a DB's pooled connections.
// It prepares lazily on each physical connection that supports PrepareDriver
// and falls back to exec_param_many elsewhere. It is safe to use from multiple
// threads; after close, operations return an error.
@[heap]
pub struct Stmt {
pub:
	query string
mut:
	pool   &Pool = unsafe { nil }
	id     u64
	mu     &sync.Mutex = sync.new_mutex()
	closed bool
	slots  map[u64]&SlotState = map[u64]&SlotState{}
}

// prepare creates a pooled prepared statement for query.
// Close the statement when it is no longer needed.
pub fn (mut database DB) prepare(query string) !&Stmt {
	if query.trim_space() == '' {
		return error('db: statement query must not be empty')
	}
	if isnil(database.pool) {
		return error('db: database is not open')
	}
	mut pool := database.pool
	return &Stmt{
		query: query
		pool:  pool
		id:    pool.new_stmt_id()
	}
}

// exec executes the statement with params and returns all result rows.
pub fn (mut statement Stmt) exec(params []string) ![]DriverRow {
	return statement.run(params, false)
}

// exec_one executes the statement with params and returns one result row.
pub fn (mut statement Stmt) exec_one(params []string) !DriverRow {
	rows := statement.run(params, true)!
	if rows.len == 0 {
		return error('db: query returned no rows')
	}
	return rows[0]
}

// close releases every prepared handle held by this statement.
// It is idempotent; later operations return an error.
pub fn (mut statement Stmt) close() ! {
	statement.mu.lock()
	if statement.closed {
		statement.mu.unlock()
		return
	}
	statement.closed = true
	slots := statement.slots.values()
	statement.slots = map[u64]&SlotState{}
	statement.mu.unlock()
	mut errors := []string{}
	for i in 0 .. slots.len {
		mut slot := slots[i]
		errors << slot.close_entries_for(statement.id)
	}
	if errors.len > 0 {
		return error(errors.join('; '))
	}
}

fn (mut statement Stmt) run(params []string, one bool) ![]DriverRow {
	statement.mu.lock()
	if statement.closed {
		statement.mu.unlock()
		return error('db: statement is closed')
	}
	mut pool := statement.pool
	statement.mu.unlock()
	if isnil(pool) {
		return error('db: statement is not attached to a pool')
	}
	mut conn := pool.acquire()!
	defer { conn.close() or {} }
	statement.mu.lock()
	if statement.closed {
		statement.mu.unlock()
		return error('db: statement is closed')
	}
	if conn.id !in statement.slots {
		statement.slots[conn.id] = conn.slot
	}
	statement.mu.unlock()
	return conn.exec_stmt(statement, params, one)
}

fn (mut c Conn) exec_stmt(statement &Stmt, params []string, one bool) ![]DriverRow {
	c.state.mu.lock()
	defer { c.state.mu.unlock() }
	c.ensure_active()!
	mut slot := c.slot
	if !isnil(slot) {
		slot.mu.lock()
		defer { slot.mu.unlock() }
		if slot.closed {
			return error('db: connection is closed')
		}
	}
	statement.mu.lock()
	mut closed := statement.closed
	statement.mu.unlock()
	if closed {
		return error('db: statement is closed')
	}
	if mut c.state.driver is PrepareDriver {
		if isnil(slot) {
			return error('db: connection has no pool slot')
		}
		key := stmt_entry_key(statement.id, statement.query)
		mut entry := &SlotEntry{
			prepared: unsafe { nil }
		}
		mut cached := false
		if key in slot.entries {
			entry = slot.entries[key] or { &SlotEntry{ prepared: unsafe { nil } } }
			cached = true
		}
		if !cached {
			prepared := c.state.driver.prepare(statement.query)!
			entry = &SlotEntry{
				stmt_id:  statement.id
				prepared: prepared
			}
			slot.entries[key] = entry
		}
		statement.mu.lock()
		closed = statement.closed
		statement.mu.unlock()
		if closed {
			// close raced with the prepare; do not leave an orphan handle behind
			slot.entries.delete(key)
			mut prepared := entry.prepared
			prepared.close() or {}
			return error('db: statement is closed')
		}
		mut prepared := entry.prepared
		if one {
			return [prepared.exec_one(params)!]
		}
		return prepared.exec(params)!
	}
	rows := c.state.driver.exec_param_many(statement.query, params)!
	if one {
		if rows.len == 0 {
			return error('db: query returned no rows')
		}
		return [rows[0]]
	}
	return rows
}
