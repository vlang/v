module pool

import sync
import time

struct ConcurrentPoolConn {}

fn (mut c ConcurrentPoolConn) validate() !bool {
	return true
}

fn (mut c ConcurrentPoolConn) close() ! {}

fn (mut c ConcurrentPoolConn) reset() ! {}

fn concurrent_pool_factory() !&ConnectionPoolable {
	return &ConcurrentPoolConn{}
}

fn exercise_pools(pools chan &ConnectionPool, mut wg sync.WaitGroup, mut phase sync.Barrier) {
	for {
		mut p := <-pools or { return }
		phase.wait()
		for i in 0 .. 8 {
			conn := p.get() or { panic(err) }
			if i == 0 {
				// Keep every first lease checked out for the stats and config checks.
				phase.wait()
				phase.wait()
			}
			p.put(conn) or { panic(err) }
		}
		wg.done()
	}
}

fn test_repeated_concurrent_pool_use_and_shutdown() {
	done := chan bool{cap: 1}
	watchdog := spawn fn (done chan bool) {
		select {
			_ := <-done {
			}
			30 * time.second {
				panic('concurrent pool use and shutdown did not complete in time')
			}
		}
	}(done)
	defer {
		done <- true
		watchdog.wait()
	}

	// The first barrier prevents a worker from taking two jobs for the same pool.
	worker_count := 20
	mut wg := sync.new_waitgroup()
	mut phase := sync.new_barrier(worker_count + 2)
	pools := chan &ConnectionPool{cap: worker_count}
	mut clients := []thread{cap: worker_count}
	for _ in 0 .. worker_count {
		clients << spawn exercise_pools(pools, mut wg, mut phase)
	}
	defer {
		pools.close()
		clients.wait()
	}

	// Repeat in one process to exercise maintenance thread shutdown and later pools.
	for _ in 0 .. 12 {
		config := ConnectionPoolConfig{
			max_conns:      64
			min_idle_conns: 4
			idle_timeout:   100 * time.millisecond
			get_timeout:    10 * time.second
		}
		mut p := new_connection_pool(concurrent_pool_factory, config)!
		wg.add(worker_count + 2)
		for _ in 0 .. worker_count {
			pools <- p
		}
		spawn fn [worker_count] (mut p ConnectionPool, mut wg sync.WaitGroup, mut phase sync.Barrier) {
			defer { wg.done() }
			phase.wait()
			phase.wait()
			for i in 0 .. 40 {
				stats := p.stats()
				assert stats.total_conns <= 64
				assert stats.idle_conns <= stats.total_conns
				if i == 0 {
					assert stats.active_conns == worker_count
					phase.wait()
				}
			}
		}(mut p, mut wg, mut phase)
		spawn fn (mut p ConnectionPool, mut wg sync.WaitGroup, mut phase sync.Barrier, config ConnectionPoolConfig) {
			defer { wg.done() }
			phase.wait()
			phase.wait()
			for i in 0 .. 12 {
				p.update_config(config) or { panic(err) }
				if i == 0 {
					phase.wait()
				}
			}
		}(mut p, mut wg, mut phase, config)
		wg.wait()
		released := p.stats()
		assert released.active_conns == 0
		assert released.waiting_clients == 0
		p.close()
		stats := p.stats()
		assert stats.total_conns == 0
		assert stats.idle_conns == 0
		if _ := p.get() {
			assert false, 'closed pool returned a connection'
		} else {
			assert err.msg().contains('closed')
		}
	}
}

struct ShrinkTestConnection {}

fn (mut c ShrinkTestConnection) validate() !bool {
	return true
}

fn (mut c ShrinkTestConnection) close() ! {}

fn (mut c ShrinkTestConnection) reset() ! {}

fn test_maintenance_after_lowering_max_connections() {
	factory := fn () !&ConnectionPoolable {
		return &ShrinkTestConnection{}
	}
	mut p := new_connection_pool(factory, ConnectionPoolConfig{
		max_conns:      5
		min_idle_conns: 3
	})!
	defer {
		p.close()
	}
	assert p.stats().total_conns == 3
	p.update_config(ConnectionPoolConfig{
		max_conns:      2
		min_idle_conns: 1
	})!
	// Invoke maintenance directly so that the regression does not depend on thread timing.
	p.prune_connections()
	pruned := p.stats()
	assert pruned.total_conns == 3
	assert pruned.idle_conns == 3
	conn := p.get()!
	p.put(conn)!
	assert p.stats().total_conns == 3
}

// ConnSource hands out PooledConn values and keeps every one it created, so a
// test can inspect and mutate the connection the pool is actually holding.
@[heap]
struct ConnSource {
mut:
	conns     []&PooledConn
	fail_next int
	failures  int
	made      int
}

// create is the factory handed to new_connection_pool.
fn conn_source(mut src ConnSource) fn () !&ConnectionPoolable {
	return fn [mut src] () !&ConnectionPoolable {
		if src.failures < src.fail_next {
			src.failures++
			return error('connection creation failed')
		}
		src.made++
		mut conn := &PooledConn{
			id: 'c${src.made}'
		}
		src.conns << conn
		return conn
	}
}

@[heap]
struct PooledConn {
	validated ?chan bool
mut:
	healthy    bool = true
	close_flag bool
	reset_flag bool
	closed     int
	resets     int
	id         string
}

fn (mut c PooledConn) validate() !bool {
	if validated := c.validated {
		_ = validated.try_push(true)
	}
	return c.healthy
}

fn (mut c PooledConn) close() ! {
	if c.close_flag {
		return error('simulated close error')
	}
	c.closed++
}

fn (mut c PooledConn) reset() ! {
	if c.reset_flag {
		return error('simulated reset error')
	}
	c.resets++
}

fn test_connection_pool_config_defaults() {
	config := ConnectionPoolConfig{}
	assert config.max_conns == 20
	assert config.min_idle_conns == 5
	assert config.max_lifetime == time.hour
	assert config.idle_timeout == 30 * time.minute
	assert config.get_timeout == 5 * time.second
	assert config.retry_base_delay == time.second
	assert config.max_retry_delay == 30 * time.second
	assert config.max_retry_attempts == 5
}

fn test_new_connection_pool_rejects_every_invalid_config_field() {
	mut src := &ConnSource{}
	factory := conn_source(mut src)

	mut rejected := 0
	invalid := [
		ConnectionPoolConfig{
			max_conns: -1
		},
		ConnectionPoolConfig{
			max_conns: 0
		},
		ConnectionPoolConfig{
			max_conns:      2
			min_idle_conns: -1
		},
		ConnectionPoolConfig{
			max_conns:      2
			min_idle_conns: 3
		},
		ConnectionPoolConfig{
			max_lifetime: -1
		},
		ConnectionPoolConfig{
			idle_timeout: -1
		},
		ConnectionPoolConfig{
			max_lifetime: 5 * time.second
			idle_timeout: 10 * time.second
		},
		ConnectionPoolConfig{
			get_timeout: -1
		},
		ConnectionPoolConfig{
			retry_base_delay: -1
		},
		ConnectionPoolConfig{
			max_retry_delay: -1
		},
		ConnectionPoolConfig{
			max_retry_attempts: -1
		},
	]
	for config in invalid {
		rejected++
		if _ := new_connection_pool(factory, config) {
			assert false, 'invalid config #${rejected} was accepted'
		} else {
			assert err.code() == 0
		}
	}
	assert rejected == invalid.len
}

fn test_invalid_config_is_rejected_before_any_connection_is_created() {
	mut src := &ConnSource{}
	factory := conn_source(mut src)

	for config in [
		ConnectionPoolConfig{
			max_conns: 0
		},
		ConnectionPoolConfig{
			max_lifetime: -1
		},
		ConnectionPoolConfig{
			idle_timeout: time.minute
			max_lifetime: time.second
		},
	] {
		if _ := new_connection_pool(factory, config) {
			assert false, 'invalid config was accepted'
		}
	}
	assert src.made == 0
	assert src.conns.len == 0
}

fn test_boundary_configs_are_accepted() {
	mut src := &ConnSource{}
	factory := conn_source(mut src)

	// min_idle_conns equal to max_conns, and every duration at its zero limit.
	mut p := new_connection_pool(factory, ConnectionPoolConfig{
		max_conns:          2
		min_idle_conns:     2
		max_lifetime:       0
		idle_timeout:       0
		get_timeout:        0
		retry_base_delay:   0
		max_retry_delay:    0
		max_retry_attempts: 0
	})!
	// Zero lifetime and idle limits expire connections immediately. Only check
	// that the configuration is accepted; acquisition can legitimately time out.
	p.close()
	assert src.made >= 2
	assert p.stats().total_conns == 0
}

fn test_zero_get_timeout_uses_available_connections() {
	mut src := &ConnSource{}
	factory := conn_source(mut src)
	mut p := new_connection_pool(factory, ConnectionPoolConfig{
		max_conns:          2
		min_idle_conns:     2
		get_timeout:        0
		retry_base_delay:   0
		max_retry_delay:    0
		max_retry_attempts: 0
	})!
	defer {
		p.close()
	}
	assert p.stats().total_conns == 2
	c1 := p.get()!
	c2 := p.get()!
	assert p.stats().active_conns == 2
	if _ := p.get() {
		assert false, 'an exhausted pool with zero get_timeout must fail'
	} else {
		assert err.msg() == 'Connection acquisition timeout'
	}
	p.put(c1)!
	c3 := p.get()!
	assert (c3 as PooledConn).id == (c1 as PooledConn).id
	p.put(c2)!
	p.put(c3)!
	assert p.stats().active_conns == 0
}

fn test_update_config_rejects_invalid_values_and_keeps_the_pool_usable() {
	mut src := &ConnSource{}
	factory := conn_source(mut src)
	mut p := new_connection_pool(factory, ConnectionPoolConfig{
		max_conns:      4
		min_idle_conns: 1
		idle_timeout:   time.minute
	})!
	defer {
		p.close()
	}

	// Every malformed replacement is refused ...
	for config in [
		ConnectionPoolConfig{
			max_conns: 0
		},
		ConnectionPoolConfig{
			max_conns:      2
			min_idle_conns: 9
		},
		ConnectionPoolConfig{
			idle_timeout: time.hour
			max_lifetime: time.second
		},
		ConnectionPoolConfig{
			max_retry_attempts: -1
		},
	] {
		if _ := p.update_config(config) {
			assert false, 'invalid update was accepted'
		}
	}

	// ... and the previous configuration is untouched, so min_idle is still 1.
	c1 := p.get()!
	c2 := p.get()!
	assert p.stats().active_conns == 2
	p.put(c1)!
	p.put(c2)!
	stats := p.stats()
	assert stats.total_conns <= 4
	assert stats.total_conns >= 1
}

fn test_update_config_grows_the_idle_connection_count() {
	mut src := &ConnSource{}
	factory := conn_source(mut src)
	mut p := new_connection_pool(factory, ConnectionPoolConfig{
		max_conns:      6
		min_idle_conns: 1
		idle_timeout:   time.minute
	})!
	defer {
		p.close()
	}
	assert p.stats().idle_conns == 1

	p.update_config(ConnectionPoolConfig{
		max_conns:      6
		min_idle_conns: 3
		idle_timeout:   time.minute
	})!

	// The config change signals an eviction, which drives the maintenance
	// thread to top the idle pool back up.
	timer := time.new_stopwatch()
	for p.stats().idle_conns < 3 && timer.elapsed() < 2 * time.second {
		time.sleep(time.millisecond)
	}
	stats := p.stats()
	assert stats.idle_conns >= 3
	assert stats.total_conns >= 3
}

fn test_update_config_shrinking_max_conns_keeps_the_pool_usable() {
	validated := chan bool{cap: 1}
	factory := fn [validated] () !&ConnectionPoolable {
		return &PooledConn{
			validated: validated
		}
	}
	mut p := new_connection_pool(factory, ConnectionPoolConfig{
		max_conns:      5
		min_idle_conns: 3
		idle_timeout:   time.minute
	})!
	defer {
		p.close()
	}
	assert p.stats().total_conns == 3
	// Discard the validation signal from pool construction.
	mut initial_validation := false
	_ = validated.try_pop(mut initial_validation)

	// Wait for the configuration change to trigger a validation pass over the idle pool.
	p.update_config(ConnectionPoolConfig{
		max_conns:      3
		min_idle_conns: 1
		idle_timeout:   time.minute
	})!
	select {
		_ := <-validated {
		}
		2 * time.second {
			assert false, 'maintenance did not validate the idle connections after the update'
			return
		}
	}

	assert p.stats().total_conns == 3
	c := p.get()!
	assert p.stats().active_conns == 1
	p.put(c)!
	assert p.stats().active_conns == 0
}

fn test_update_config_on_a_closed_pool_errors() {
	mut src := &ConnSource{}
	factory := conn_source(mut src)
	mut p := new_connection_pool(factory, ConnectionPoolConfig{
		min_idle_conns: 1
		idle_timeout:   time.minute
	})!
	p.close()

	if _ := p.update_config(ConnectionPoolConfig{
		min_idle_conns: 2
		idle_timeout:   time.minute
	}) {
		assert false, 'update_config accepted a closed pool'
	} else {
		assert err.msg() == 'Connection pool is closed'
	}
}

@[heap]
struct LifeConn {
mut:
	healthy    bool = true
	close_flag bool
	reset_flag bool
	closed     int
	resets     int
	id         string
}

fn (mut c LifeConn) validate() !bool {
	return c.healthy
}

fn (mut c LifeConn) close() ! {
	if c.close_flag {
		return error('simulated close error')
	}
	c.closed++
}

fn (mut c LifeConn) reset() ! {
	if c.reset_flag {
		return error('simulated reset error')
	}
	c.resets++
}

// life_source returns a factory plus the record of every connection it made.
// The pool hands connections out from the end of the idle pool, so tests use
// min_idle_conns: 0 to make the first created connection the first one handed
// out, and index conns[0] to reach the object the pool is actually holding.
@[heap]
struct LifeSource {
mut:
	conns     []&LifeConn
	fail_next int
	failures  int
	made      int
}

fn life_source(mut src LifeSource) fn () !&ConnectionPoolable {
	return fn [mut src] () !&ConnectionPoolable {
		if src.failures < src.fail_next {
			src.failures++
			return error('connection creation failed')
		}
		src.made++
		mut conn := &LifeConn{
			id: 'c${src.made}'
		}
		src.conns << conn
		return conn
	}
}

fn small_pool(mut src LifeSource) !&ConnectionPool {
	return new_connection_pool(life_source(mut src), ConnectionPoolConfig{
		max_conns:      4
		min_idle_conns: 0
		idle_timeout:   time.minute
		get_timeout:    2 * time.second
	})
}

// wait_for_idle polls until the idle pool holds at least n connections, and
// reports whether that happened within the deadline. A fixed sleep would make
// these tests read as failures on a loaded machine.
fn wait_for_idle(mut p ConnectionPool, n int, budget time.Duration) bool {
	stop_at := time.utc().add(budget)
	for {
		if p.stats().idle_conns >= n {
			return true
		}
		if time.utc() > stop_at {
			return false
		}
		time.sleep(5 * time.millisecond)
	}
	return false
}

fn test_close_is_idempotent_and_clears_every_stat() {
	mut src := &LifeSource{}
	mut p := small_pool(mut src)!
	c := p.get()!
	p.put(c)!
	before := p.stats()
	assert before.total_conns == 1
	assert before.idle_conns == 1

	p.close()
	p.close()

	after := p.stats()
	assert after.total_conns == 0
	assert after.idle_conns == 0
	assert after.active_conns == 0
	assert after.waiting_clients == 0
	assert after.evicted_count == 0
	assert after.creation_errors == 0
	assert after.creating_count == 0
	assert src.conns[0].closed == 1

	if _ := p.get() {
		assert false, 'a closed pool handed out a connection'
	} else {
		assert err.msg() == 'Connection pool closed'
	}
}

fn test_put_of_an_unmanaged_connection_does_not_decrement_active_count() {
	mut src := &LifeSource{}
	mut p := new_connection_pool(life_source(mut src), ConnectionPoolConfig{
		max_conns:      2
		min_idle_conns: 0
		idle_timeout:   time.minute
		get_timeout:    2 * time.second
	})!
	defer {
		p.close()
	}
	first := p.get()!
	assert p.stats().active_conns == 1

	mut orphan := &LifeConn{
		id: 'orphan'
	}
	if _ := p.put(orphan) {
		assert false, 'an unmanaged connection was accepted'
	} else {
		assert err.msg() == 'Unmanaged connection'
	}
	assert orphan.closed == 1
	assert p.stats().active_conns == 1, 'put of an unmanaged connection changed active_count'

	second := p.get()!
	assert (second as LifeConn).id != (first as LifeConn).id
	assert p.stats().active_conns == 2
	p.put(first)!
	p.put(second)!
	assert p.stats().active_conns == 0
}

fn test_put_does_not_release_the_same_lease_twice() {
	mut src := &LifeSource{}
	mut p := small_pool(mut src)!
	defer {
		p.close()
	}
	first := p.get()!
	second := p.get()!
	p.put(first)!
	if _ := p.put(first) {
		assert false, 'duplicate return was accepted'
	} else {
		assert err.msg() == 'Connection already returned'
	}
	assert src.conns[0].resets == 1
	assert p.stats().active_conns == 1
	assert p.stats().idle_conns == 1
	again := p.get()!
	another := p.get()!
	assert (again as LifeConn).id != (another as LifeConn).id
	p.put(again)!
	p.put(another)!
	p.put(second)!
	assert p.stats().active_conns == 0
}

fn test_get_timeout_removes_waiter_before_connection_is_returned() {
	mut src := &LifeSource{}
	mut p := new_connection_pool(life_source(mut src), ConnectionPoolConfig{
		max_conns:      1
		min_idle_conns: 0
		get_timeout:    10 * time.millisecond
	})!
	defer {
		p.close()
	}
	first := p.get()!
	if _ := p.get() {
		assert false, 'acquired a second lease from an exhausted pool'
	} else {
		assert err.msg() == 'Connection acquisition timeout'
	}
	assert p.stats().waiting_clients == 0
	p.put(first)!
	again := p.get()!
	assert (again as LifeConn).id == (first as LifeConn).id
	p.put(again)!
}

fn test_put_an_unmanaged_connection_errors_and_closes_it() {
	mut src := &LifeSource{}
	mut p := small_pool(mut src)!
	defer {
		p.close()
	}
	mut orphan := &LifeConn{
		id: 'orphan'
	}
	if _ := p.put(orphan) {
		assert false, 'an unmanaged connection was accepted'
	} else {
		assert err.msg() == 'Unmanaged connection'
	}
	assert orphan.closed == 1
	assert p.stats().total_conns == 0
}

fn test_put_on_a_closed_pool_closes_the_connection() {
	mut src := &LifeSource{}
	mut p := small_pool(mut src)!
	c := p.get()!
	p.put(c)!
	p.close()
	assert src.conns[0].closed == 1

	// close() already closed it; put() closes the checked-out connection again
	// instead of returning it to the idle pool.
	p.put(c)!
	assert src.conns[0].closed == 2
	assert p.stats().idle_conns == 0
}

fn test_reset_failure_returns_the_error_and_evicts_the_connection() {
	mut src := &LifeSource{}
	mut p := small_pool(mut src)!
	defer {
		p.close()
	}
	c := p.get()!
	assert p.stats().total_conns == 1
	src.conns[0].reset_flag = true

	if _ := p.put(c) {
		assert false, 'put accepted a connection that failed to reset'
	} else {
		assert err.msg() == 'simulated reset error'
	}
	assert src.conns[0].resets == 0
	assert src.conns[0].closed == 1
	stats := p.stats()
	assert stats.total_conns == 0
	assert stats.active_conns == 0
	assert stats.idle_conns == 0

	c2 := p.get()!
	assert src.made == 2
	p.put(c2)!
}

fn test_close_failure_while_handling_a_reset_failure_is_not_reported() {
	mut src := &LifeSource{}
	mut p := small_pool(mut src)!
	defer {
		p.close()
	}
	c := p.get()!
	src.conns[0].reset_flag = true
	src.conns[0].close_flag = true

	if _ := p.put(c) {
		assert false, 'put accepted a connection that failed to reset'
	} else {
		assert err.msg() == 'simulated reset error'
	}
	assert p.stats().total_conns == 0
}

fn test_an_invalid_idle_connection_is_discarded_when_getting() {
	mut src := &LifeSource{}
	mut p := small_pool(mut src)!
	defer {
		p.close()
	}
	c := p.get()!
	p.put(c)!
	src.conns[0].healthy = false

	c2 := p.get()!
	assert src.made == 2
	assert src.conns[0].closed == 1
	assert src.conns[1].healthy
	p.put(c2)!
}

fn test_an_expired_connection_is_discarded_when_getting() {
	mut src := &LifeSource{}
	lifetime := time.minute
	mut p := new_connection_pool(life_source(mut src), ConnectionPoolConfig{
		max_conns:      4
		min_idle_conns: 0
		max_lifetime:   lifetime
		idle_timeout:   lifetime
		get_timeout:    2 * time.second
	})!
	defer {
		p.close()
	}
	c := p.get()!
	p.put(c)!
	// Age the idle connection while the eviction worker cannot inspect it.
	p.idle_pool_mutex.lock()
	p.idle_pool[0].created_at = time.utc().add(-2 * lifetime)
	p.idle_pool_mutex.unlock()

	c2 := p.get()!
	assert src.conns[0].closed == 1
	assert src.made == 2
	p.put(c2)!
}

fn test_a_waiting_client_is_woken_when_a_connection_is_returned() {
	mut src := &LifeSource{}
	mut p := new_connection_pool(life_source(mut src), ConnectionPoolConfig{
		max_conns:      2
		min_idle_conns: 0
		idle_timeout:   time.minute
		get_timeout:    time.hour
	})!
	defer {
		p.close()
	}
	first := p.get()!
	second := p.get()!
	assert p.stats().active_conns == 2

	client := spawn fn (mut p ConnectionPool) ! {
		c := p.get()!
		p.put(c)!
	}(mut p)

	// Observe the wait queue before explicitly releasing a connection.
	timer := time.new_stopwatch()
	for p.stats().waiting_clients != 1 && timer.elapsed() < 2 * time.second {
		time.sleep(time.millisecond)
	}
	waiting := p.stats()
	assert waiting.waiting_clients == 1
	assert waiting.active_conns == 2

	p.put(first)!
	// put removes the waiter from the queue before returning.
	assert p.stats().waiting_clients == 0
	client.wait()!

	assert p.stats().active_conns == 1
	assert p.stats().total_conns == 2
	p.put(second)!
}

fn test_retry_exhaustion_reports_the_underlying_factory_error() {
	mut src := &LifeSource{
		fail_next: 100
	}
	mut p := new_connection_pool(life_source(mut src), ConnectionPoolConfig{
		min_idle_conns:     0
		max_retry_attempts: 0
		retry_base_delay:   time.millisecond
		idle_timeout:       time.minute
	})!
	defer {
		p.close()
	}

	if _ := p.get() {
		assert false, 'a failing factory produced a connection'
	} else {
		assert err.msg() == 'Connection creation failed after 0 attempts: connection creation failed'
	}
	assert src.made == 0
	assert p.stats().creation_errors == 0
	assert p.stats().total_conns == 0
}

fn test_creation_failures_are_counted_up_to_the_retry_limit() {
	mut src := &LifeSource{
		fail_next: 2
	}
	mut p := new_connection_pool(life_source(mut src), ConnectionPoolConfig{
		min_idle_conns:     0
		max_retry_attempts: 5
		retry_base_delay:   0
		idle_timeout:       time.minute
	})!
	defer {
		p.close()
	}
	c := p.get()!
	assert src.made == 1
	assert p.stats().creation_errors == 2
	p.put(c)!
}

fn test_recovery_and_every_eviction_priority_leave_the_pool_usable() {
	mut src := &LifeSource{}
	mut p := new_connection_pool(life_source(mut src), ConnectionPoolConfig{
		max_conns:      4
		min_idle_conns: 1
		idle_timeout:   time.minute
	})!
	defer {
		p.close()
	}
	for priority in [EvictionPriority.low, .medium, .high, .urgent] {
		p.send_eviction(priority)
	}
	p.signal_recovery_event()
	for _ in 0 .. 400 {
		if p.stats().total_conns >= 1 {
			break
		}
		time.sleep(5 * time.millisecond)
	}

	c := p.get()!
	assert p.stats().active_conns == 1
	p.put(c)!
	assert p.stats().active_conns == 0
}

fn test_stats_reports_the_pool_timestamp_and_no_in_flight_creations() {
	mut src := &LifeSource{}
	before := time.utc()
	mut p := small_pool(mut src)!
	after := time.utc()
	defer {
		p.close()
	}
	stats := p.stats()
	assert stats.created_at.unix() > 0
	assert stats.created_at >= before
	assert stats.created_at <= after
	assert stats.creating_count == 0
}

fn test_eviction_priority_enum_names() {
	assert EvictionPriority.low.str() == 'low'
	assert EvictionPriority.medium.str() == 'medium'
	assert EvictionPriority.high.str() == 'high'
	assert EvictionPriority.urgent.str() == 'urgent'
}
