module db

import context
import time

struct ConfigDriverFactory {
	config DriverConfig
}

fn (factory ConfigDriverFactory) connect() !&Driver {
	return open(factory.config)
}

// DB is a pool-backed SQL handle. Each operation borrows and releases one connection.
@[heap]
pub struct DB {
mut:
	pool &Pool
}

// open_pooled constructs a lazily connected pool for a built-in database driver.
// Connection errors are reported when a connection is first acquired.
pub fn open_pooled(config DriverConfig, cfg PoolConfig) &DB {
	return &DB{ pool: new_pool(ConfigDriverFactory{ config: config }, cfg) }
}

// new_db constructs a lazily connected SQL handle using a third-party driver factory.
pub fn new_db(factory DriverFactory, cfg PoolConfig) &DB {
	return &DB{ pool: new_pool(factory, cfg) }
}

// acquire pins a connection for multiple statements or backend-specific SQL transactions.
pub fn (mut database DB) acquire() !&Conn {
	return database.pool.acquire()
}

// acquire_ctx pins a connection like acquire, stopping if ctx is canceled while
// waiting for pool capacity.
pub fn (mut database DB) acquire_ctx(mut ctx context.Context) !&Conn {
	return database.pool.acquire_ctx(mut ctx)
}

// exec executes query on an acquired connection and returns it to the pool.
pub fn (mut database DB) exec(query string) ![]DriverRow {
	mut c := database.acquire()!
	defer { c.close() or {} }
	return c.exec(query)
}

// exec_ctx executes query like exec. If ctx is canceled while the query runs,
// an interrupt-capable driver aborts it and the context error is returned; the
// connection is discarded instead of reused. Drivers without an interrupt hook
// finish the query before returning.
pub fn (mut database DB) exec_ctx(mut ctx context.Context, query string) ![]DriverRow {
	mut c := database.acquire_ctx(mut ctx)!
	defer { c.close() or {} }
	check_context(mut ctx)!
	return c.exec_ctx(mut ctx, query)
}

// exec_one returns one row and returns the acquired connection to the pool.
// When the query succeeds but returns no rows, it returns `ErrNoRows`.
pub fn (mut database DB) exec_one(query string) !DriverRow {
	mut c := database.acquire()!
	defer { c.close() or {} }
	return c.exec_one(query)
}

// exec_one_ctx returns one row like exec_one. If ctx is canceled while the
// query runs, an interrupt-capable driver aborts it and the context error is
// returned; the connection is discarded instead of reused.
pub fn (mut database DB) exec_one_ctx(mut ctx context.Context, query string) !DriverRow {
	mut c := database.acquire_ctx(mut ctx)!
	defer { c.close() or {} }
	check_context(mut ctx)!
	return c.exec_one_ctx(mut ctx, query)
}

// exec_param_many executes a parameterized query and releases the acquired connection.
pub fn (mut database DB) exec_param_many(query string, params []string) ![]DriverRow {
	mut c := database.acquire()!
	defer { c.close() or {} }
	return c.exec_param_many(query, params)
}

// exec_param_many_ctx executes a parameterized query like exec_param_many.
// If ctx is canceled while the query runs, an interrupt-capable driver aborts
// it and the context error is returned; the connection is discarded.
pub fn (mut database DB) exec_param_many_ctx(mut ctx context.Context, query string, params []string) ![]DriverRow {
	mut c := database.acquire_ctx(mut ctx)!
	defer { c.close() or {} }
	check_context(mut ctx)!
	return c.exec_param_many_ctx(mut ctx, query, params)
}

// query executes query and returns a Rows cursor over its result.
//
// The result is currently materialized before query returns, so the acquired
// connection is already back in the pool and Rows holds no connection. Call
// close when finished, or read to the end, which closes the cursor.
pub fn (mut database DB) query(query string) !&Rows {
	return database.query_param_many(query, [])
}

// query_param_many executes a parameterized query and returns a Rows cursor.
// It uses exec_param_many only when params is non-empty, so drivers without
// parameter support still work for plain queries.
pub fn (mut database DB) query_param_many(query string, params []string) !&Rows {
	mut c := database.acquire()!
	defer { c.close() or {} }
	rows := if params.len == 0 { c.exec(query)! } else { c.exec_param_many(query, params)! }
	names := if rows.len > 0 { rows[0].names.clone() } else { []string{} }
	return &Rows{
		names: names
		rows:  rows
	}
}

// query_nullable buffers rows with SQL NULL metadata. Pass [] for a plain query.
// Drivers without NullableDriver support return an error before executing the query.
pub fn (mut database DB) query_nullable(query string, params []string) !&NullableRows {
	mut c := database.acquire()!
	defer { c.close() or {} }
	rows := c.exec_nullable(query, params)!
	return &NullableRows{
		Rows:  Rows{
			names: if rows.len > 0 { rows[0].names.clone() } else { []string{} }
			rows:  rows.map(it.DriverRow)
		}
		nulls: rows.map(it.nulls)
	}
}

// ping verifies that a connection can be acquired and validated.
pub fn (mut database DB) ping() ! {
	mut c := database.acquire()!
	defer { c.close() or {} }
	if !c.validate()! { return error('db: connection is invalid') }
}

// close stops acquisition and closes idle connections; borrowed connections close on release.
pub fn (mut database DB) close() ! {
	database.pool.close()
}

// close_ctx stops acquisition and waits for all physical connections to close.
// A canceled wait can be retried with another context.
pub fn (mut database DB) close_ctx(mut ctx context.Context) ! {
	database.pool.close_ctx(mut ctx)!
}

// stats returns a consistent snapshot of pool counters.
pub fn (mut database DB) stats() PoolStats {
	return database.pool.stats()
}

// set_max_open_conns changes the physical connection limit; zero means unlimited.
pub fn (mut database DB) set_max_open_conns(n int) {
	database.pool.set_max_open(n)
}

// set_max_idle_conns changes the retained idle connection limit.
pub fn (mut database DB) set_max_idle_conns(n int) {
	database.pool.set_max_idle(n)
}

// set_conn_max_lifetime changes physical connection lifetime; zero disables expiration.
pub fn (mut database DB) set_conn_max_lifetime(d time.Duration) {
	database.pool.set_max_lifetime(d)
}

// set_conn_max_idle_time changes how long a connection may stay idle before it is
// closed instead of reused; zero disables expiration.
pub fn (mut database DB) set_conn_max_idle_time(d time.Duration) {
	database.pool.set_max_idle_time(d)
}
