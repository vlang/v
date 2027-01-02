module pool

struct ShutdownTestConn {}

fn (mut c ShutdownTestConn) validate() !bool {
	return true
}

fn (mut c ShutdownTestConn) close() ! {}

fn (mut c ShutdownTestConn) reset() ! {}

fn shutdown_test_factory() !&ConnectionPoolable {
	return &ShutdownTestConn{}
}

fn new_shutdown_test_pool() !&ConnectionPool {
	return new_connection_pool(shutdown_test_factory, ConnectionPoolConfig{
		max_conns:      3
		min_idle_conns: 1
	})
}

fn test_eviction_sends_after_close_do_not_panic() {
	mut p := new_shutdown_test_pool()!
	p.close()

	// close() must never leave eviction_ch closed while callers can still
	// attempt to send to it.
	p.send_eviction(.low)
	p.signal_recovery_event()
	p.update_config(ConnectionPoolConfig{
		max_conns:      3
		min_idle_conns: 1
	}) or {
		assert err.msg().contains('closed')
	}
}

fn test_eviction_flood_does_not_deadlock_maintenance_or_close() {
	mut p := new_shutdown_test_pool()!
	// Hold idle_pool_mutex so prune_connections blocks while the eviction
	// channel fills up. Sends must be bounded/non-blocking instead of waiting
	// for a lock that the maintenance thread holds.
	p.idle_pool_mutex.lock()
	for _ in 0 .. eviction_ch_cap * 2 {
		p.send_eviction(.urgent)
	}
	p.idle_pool_mutex.unlock()
	conn := p.get()!
	p.put(conn)!
	p.close()
}
