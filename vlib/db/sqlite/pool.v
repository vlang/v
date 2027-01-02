module sqlite

// ConnectionPool is the legacy sqlite-specific connection pool. Use db.open_pooled()
// or db.new_db() with db.Pool instead: new_connection_pool, the only way to get a pool
// that works, is deprecated.
pub struct ConnectionPool {
mut:
	connections chan DB
	config      string
}

// new_connection_pool creates a new connection pool with the given size and configuration.
@[deprecated: 'use db.open_pooled() or db.new_db() with db.Pool instead']
pub fn new_connection_pool(config string, size int) !ConnectionPool {
	mut connections := chan DB{cap: size}
	for _ in 0 .. size {
		conn := connect(config)!
		connections <- conn
	}
	return ConnectionPool{
		connections: connections
		config:      config
	}
}

// acquire gets a connection from the pool
@[deprecated: 'use db.open_pooled() or db.new_db() with db.Pool instead']
pub fn (mut pool ConnectionPool) acquire() !DB {
	return <-pool.connections or { return error('Failed to acquire a connection from the pool') }
}

// release returns a connection back to the pool.
@[deprecated: 'use db.open_pooled() or db.new_db() with db.Pool instead']
pub fn (mut pool ConnectionPool) release(conn DB) {
	pool.connections <- conn
}

// close closes all connections in the pool.
@[deprecated: 'use db.open_pooled() or db.new_db() with db.Pool instead']
pub fn (mut pool ConnectionPool) close() {
	for _ in 0 .. pool.connections.len {
		mut conn := <-pool.connections or { break }
		conn.close() or { panic('Failed to close connection: ${err}') }
	}
}
