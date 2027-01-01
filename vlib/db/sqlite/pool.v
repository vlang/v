module sqlite

// ConnectionPool is the legacy sqlite-specific connection pool.
@[deprecated: 'use db.open_pooled() or db.new_db() with db.Pool instead']
pub struct ConnectionPool {
mut:
	connections chan DB
	config      string
}

// new_connection_pool creates a new connection pool with the given size and configuration.
// It opens `size` connections eagerly; each connect performs unbounded file IO
// and each channel send blocks until the channel has room. No timeout is applied.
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

// acquire gets a connection from the pool, blocking on the connections channel
// receive until a connection is released; the wait is unbounded with no timeout
// or try_ variant. Use db.Pool.acquire_ctx for a cancellable acquire.
@[deprecated: 'use db.open_pooled() or db.new_db() with db.Pool instead']
pub fn (mut pool ConnectionPool) acquire() !DB {
	return <-pool.connections or { return error('Failed to acquire a connection from the pool') }
}

// release returns a connection back to the pool. It blocks on the connections
// channel send if the channel is full; the wait is unbounded with no try_ variant.
@[deprecated: 'use db.open_pooled() or db.new_db() with db.Pool instead']
pub fn (mut pool ConnectionPool) release(conn DB) {
	pool.connections <- conn
}

// close closes all connections in the pool. It blocks on channel receives while
// draining idle connections and on each driver close; the wait is unbounded.
@[deprecated: 'use db.open_pooled() or db.new_db() with db.Pool instead']
pub fn (mut pool ConnectionPool) close() {
	for _ in 0 .. pool.connections.len {
		mut conn := <-pool.connections or { break }
		conn.close() or { panic('Failed to close connection: ${err}') }
	}
}
