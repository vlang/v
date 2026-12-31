// vtest build: !windows // msvc hung, maybe sync/atomic bug, gcc on windows does too, although less frequently
module pool

import time
import rand

// Mock connection implementation
struct MockConn {
mut:
	healthy    bool
	close_flag bool
	reset_flag bool
	closed     int
	id         string
}

fn (mut c MockConn) validate() !bool {
	return c.healthy
}

fn (mut c MockConn) close() ! {
	if c.close_flag {
		return error('simulated close error')
	}
	c.closed++
}

fn (mut c MockConn) reset() ! {
	if c.reset_flag {
		return error('simulated reset error')
	}
}

// Test utility functions
fn create_mock_factory(mut arr []&ConnectionPoolable, healthy bool, fail_times int) fn () !&ConnectionPoolable {
	mut count := 0
	return fn [mut arr, healthy, fail_times, mut count] () !&ConnectionPoolable {
		if count < fail_times {
			count++
			return error('connection creation failed')
		}
		mut conn := &MockConn{
			healthy: healthy
			id:      rand.uuid_v7()
		}
		arr << conn
		return conn
	}
}

fn is_same_conn(conn1 &ConnectionPoolable, conn2 &ConnectionPoolable) bool {
	c1 := conn1 as MockConn
	c2 := conn2 as MockConn
	return c1.id == c2.id
}

// Test cases
fn test_basic_usage() {
	for _ in 0 .. 1 {
		mut test_conns := []&ConnectionPoolable{}
		factory := create_mock_factory(mut test_conns, true, 0)
		config := ConnectionPoolConfig{
			max_conns:      5
			min_idle_conns: 2
			idle_timeout:   100 * time.millisecond
			get_timeout:    50 * time.millisecond
		}

		mut p := new_connection_pool(factory, config)!

		// Acquire a connection
		mut conn1 := p.get()!
		assert p.stats().active_conns == 1

		// Acquire multiple connections
		mut conns := [p.get()!, p.get()!, p.get()!]
		assert p.stats().active_conns == 4

		// Return connections
		for c in conns {
			p.put(c)!
		}
		p.put(conn1)!
		assert p.stats().active_conns == 0
		assert p.stats().total_conns >= 4
		p.close()
	}
}

fn test_pool_exhaustion() {
	for i in 0 .. 1 {
		mut test_conns := []&ConnectionPoolable{}
		factory := create_mock_factory(mut test_conns, true, 0)
		config := ConnectionPoolConfig{
			max_conns:      2
			min_idle_conns: 1
			get_timeout:    10 * time.millisecond
		}

		mut p := new_connection_pool(factory, config)!

		// Acquire all connections
		c1 := p.get()!
		c2 := p.get()!
		assert !is_same_conn(c1, c2)
		assert p.stats().active_conns == 2

		// Attempt to acquire third connection (should timeout)
		p.get() or { assert err.msg().contains('timeout') }

		// After returning, should be able to acquire again
		p.put(c2)!
		c3 := p.get()!
		assert is_same_conn(c3, c2)
		assert p.stats().active_conns == 2
		p.close()
	}
}

fn test_connection_validation() {
	mut test_conns := []&ConnectionPoolable{}
	factory := create_mock_factory(mut test_conns, false, 0) // Create unhealthy connections
	config := ConnectionPoolConfig{
		min_idle_conns: 1
	}

	mut p := new_connection_pool(factory, config) or {
		assert err.msg().contains('connection validation failed')
		return
	}
	defer {
		p.close()
	}
}

fn test_eviction() {
	mut test_conns := []&ConnectionPoolable{}
	factory := create_mock_factory(mut test_conns, true, 0)
	lifetime := time.minute
	config := ConnectionPoolConfig{
		max_lifetime:   lifetime
		idle_timeout:   lifetime
		min_idle_conns: 0
	}

	mut p := new_connection_pool(factory, config)!
	defer {
		p.close()
	}

	// Acquire and return a connection
	c1 := p.get()!
	p.put(c1)!

	// Age the idle connection while the eviction worker cannot inspect it.
	p.idle_pool_mutex.lock()
	p.idle_pool[0].created_at = time.utc().add(-2 * lifetime)
	p.idle_pool_mutex.unlock()
	p.send_eviction(.urgent)
	timer := time.new_stopwatch()
	mut stats := p.stats()
	for stats.evicted_count == 0 && timer.elapsed() < 2 * time.second {
		time.sleep(time.millisecond)
		stats = p.stats()
	}
	assert stats.evicted_count > 0
	assert stats.total_conns == 0
	assert stats.idle_conns == 0
	c2 := p.get()!
	assert !is_same_conn(c1, c2)
	assert p.stats().total_conns == 1
	assert p.stats().evicted_count > 0
}

fn test_retry_mechanism() {
	mut test_conns := []&ConnectionPoolable{}
	factory := create_mock_factory(mut test_conns, true, 3) // First 3 attempts fail
	config := ConnectionPoolConfig{
		max_retry_attempts: 5
		retry_base_delay:   0
		min_idle_conns:     0 // No idle connections
	}

	mut p := new_connection_pool(factory, config)!
	defer {
		p.close()
	}
	// Should successfully create connection after retries
	conn := p.get()!
	assert test_conns.len == 1
	assert is_same_conn(conn, test_conns[0])
	assert p.stats().creation_errors == 3
}

fn test_concurrent_access() {
	mut test_conns := []&ConnectionPoolable{}
	factory := create_mock_factory(mut test_conns, true, 0)
	config := ConnectionPoolConfig{
		max_conns: 10
	}

	mut p := new_connection_pool(factory, config)!
	defer {
		p.close()
	}
	release := chan bool{}
	worker_count := 2 * config.max_conns
	mut workers := []thread !{cap: worker_count}
	for _ in 0 .. worker_count {
		workers << spawn fn (mut p ConnectionPool, release chan bool) ! {
			conn := p.get()!
			_ := <-release or { false }
			p.put(conn)!
		}(mut p, release)
	}

	// Hold the first leases until the remaining clients are queued.
	timer := time.new_stopwatch()
	mut peak := p.stats()
	for (peak.active_conns != config.max_conns || peak.waiting_clients != worker_count - config.max_conns)
		&& timer.elapsed() < 2 * time.second {
		time.sleep(time.millisecond)
		peak = p.stats()
	}
	release.close()
	workers.wait()!
	assert peak.active_conns == config.max_conns
	assert peak.waiting_clients == worker_count - config.max_conns
	stats := p.stats()
	assert stats.total_conns <= config.max_conns
	assert stats.active_conns == 0
}

fn test_pool_close() {
	mut test_conns := []&ConnectionPoolable{}
	factory := create_mock_factory(mut test_conns, true, 0)

	mut p := new_connection_pool(factory, ConnectionPoolConfig{})!
	c := p.get()!
	p.put(c)!
	assert p.stats().active_conns == 0
	assert p.stats().idle_conns >= 5

	p.close()

	// Attempt to acquire connection after close
	p.get() or { assert err.msg().contains('closed') }
	assert p.stats().active_conns == 0
	assert p.stats().idle_conns == 0

	// Verify connection was closed
	mock_conn := test_conns[0] as MockConn
	assert mock_conn.closed == 1
}

fn test_config_update() {
	mut dummy := []&ConnectionPoolable{}
	mut p := new_connection_pool(create_mock_factory(mut dummy, true, 0), ConnectionPoolConfig{
		max_conns:      2
		min_idle_conns: 1
	})!
	defer {
		p.close()
	}
	assert p.stats().idle_conns == 1

	// Modify configuration
	new_config := ConnectionPoolConfig{
		max_conns:      5
		min_idle_conns: 3
	}

	p.update_config(new_config)!

	timer := time.new_stopwatch()
	for p.stats().idle_conns < new_config.min_idle_conns && timer.elapsed() < 2 * time.second {
		time.sleep(time.millisecond)
	}
	assert p.stats().idle_conns >= new_config.min_idle_conns
}

fn test_error_handling() {
	factory := fn () !&ConnectionPoolable {
		return &MockConn{ healthy: true, reset_flag: true }
	}
	mut p := new_connection_pool(factory, min_idle_conns: 0)!
	defer { p.close() }
	lease := p.get()!
	assert p.stats().active_conns == 1

	// A failed close of an unmanaged connection cannot release another lease.
	unmanaged := &MockConn{ close_flag: true }
	if _ := p.put(unmanaged) {
		assert false, 'expected close failure'
	} else {
		assert err.msg() == 'simulated close error'
	}
	assert p.stats().active_conns == 1

	// Return the exact interface acquired by get, so the managed reset runs.
	if _ := p.put(lease) {
		assert false, 'expected reset failure'
	} else {
		assert err.msg() == 'simulated reset error'
	}
	assert p.stats().active_conns == 0
	assert p.stats().total_conns == 0
}

fn test_get_timeout_limits_creation_retries() {
	mut created := []&ConnectionPoolable{}
	factory := create_mock_factory(mut created, true, 1)
	mut p := new_connection_pool(factory, ConnectionPoolConfig{
		min_idle_conns:   0
		get_timeout:      20 * time.millisecond
		retry_base_delay: time.second
	})!
	defer { p.close() }
	sw := time.new_stopwatch()
	if _ := p.get() {
		assert false, 'the second attempt would be past the deadline'
	} else {
		assert err.msg() == 'Connection acquisition timeout'
	}
	assert sw.elapsed() < time.second
	assert created.len == 0
	assert p.stats().creation_errors == 1
	conn := p.get()!
	p.put(conn)!
}

fn test_expired_creation_deadline_skips_factory() {
	mut created := []&ConnectionPoolable{}
	factory := create_mock_factory(mut created, true, 0)
	mut p := new_connection_pool(factory, min_idle_conns: 0)!
	defer { p.close() }
	if _ := p.create_conn_with_retry(time.utc().add(-time.second)) {
		assert false
	} else {
		assert err.msg() == 'Connection acquisition timeout'
	}
	assert created.len == 0
}
