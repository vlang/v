module db

import context
import sync
import time

// BudgetTestState backs a lightweight driver factory. `delay` is applied to
// connect and validate so stage timing assertions do not depend on clock
// resolution; it is zero for all other tests.
@[heap]
struct BudgetTestState {
mut:
	mu            &sync.Mutex = sync.new_mutex()
	opened        int
	closed        int
	delay         time.Duration
	fail_close_id int
	block_close   bool
	release_close chan bool
}

struct BudgetTestFactory {
	state &BudgetTestState
}

fn (factory BudgetTestFactory) connect() !&Driver {
	mut state := factory.state
	state.mu.lock()
	state.opened++
	id := state.opened
	state.mu.unlock()
	if state.delay > 0 { time.sleep(state.delay) }
	return &BudgetTestDriver{ state: state, id: id }
}

@[heap]
struct BudgetTestDriver {
	id int
mut:
	state &BudgetTestState
}

fn (mut driver BudgetTestDriver) exec(_ string) ![]DriverRow {
	return [DriverRow{ vals: [driver.id.str()], names: ['id'] }]
}

fn (mut driver BudgetTestDriver) exec_one(query string) !DriverRow {
	return driver.exec(query)![0]
}

fn (mut driver BudgetTestDriver) exec_param_many(query string, _ []string) ![]DriverRow {
	return driver.exec(query)
}

fn (mut driver BudgetTestDriver) validate() !bool {
	if driver.state.delay > 0 { time.sleep(driver.state.delay) }
	return true
}

fn (mut driver BudgetTestDriver) reset() ! {
}

fn (mut driver BudgetTestDriver) close() ! {
	mut state := driver.state
	if driver.id == state.fail_close_id { return error('still open') }
	if state.block_close { _ := <-state.release_close }
	state.mu.lock()
	state.closed++
	state.mu.unlock()
}

fn budget_test_waiter(mut pool Pool, result chan string) {
	mut conn := pool.acquire() or {
		result <- err.msg()
		return
	}
	row := conn.exec_one('id') or { panic(err) }
	result <- row.val(0)
	conn.close() or { panic(err) }
}

fn wait_for_budget_waiter(mut pool Pool) {
	watch := time.new_stopwatch()
	for pool.stats().wait_count == 0 {
		assert watch.elapsed() < 5 * time.second, 'waiter did not enter pool'
		time.sleep(time.millisecond)
	}
}

fn test_pool_acquire_budget_times_out_waiting_for_capacity() {
	state := &BudgetTestState{}
	mut pool := new_pool(BudgetTestFactory{state},
		max_open_conns: 1
		acquire_budget: 40 * time.millisecond
	)
	defer { pool.close() }
	mut held := pool.acquire()!
	watch := time.new_stopwatch()
	if _ := pool.acquire() {
		assert false, 'acquire_budget must bound waiting for capacity'
	} else {
		assert err.msg() == 'db: pool acquire budget exceeded', err.msg()
	}
	assert watch.elapsed() >= 35 * time.millisecond
	assert watch.elapsed() < time.second
	stats := pool.stats()
	assert stats.wait_count == 0
	assert stats.overload_count == 0
	assert stats.in_use == 1
	held.close()!
	mut conn := pool.acquire()!
	assert conn.exec_one('id')!.val(0) == '1'
	conn.close()!
}

fn test_pool_acquire_budget_respects_context_deadline() {
	state := &BudgetTestState{}
	mut pool := new_pool(BudgetTestFactory{state},
		max_open_conns: 1
		acquire_budget: time.second
	)
	defer { pool.close() }
	mut held := pool.acquire()!
	mut bg := context.background()
	mut ctx, cancel := context.with_timeout(mut bg, 30 * time.millisecond)
	defer { cancel() }
	if _ := pool.acquire_ctx(mut ctx) {
		assert false, 'the shorter context deadline must win'
	} else {
		assert err.msg() == 'context deadline exceeded', err.msg()
	}
	assert pool.stats().wait_count == 0
	assert pool.stats().overload_count == 0
	held.close()!
}

fn test_pool_max_waiters_fails_fast_and_counts_overloads() {
	state := &BudgetTestState{}
	mut pool := new_pool(BudgetTestFactory{state}, max_open_conns: 1, max_waiters: 1)
	defer { pool.close() }
	mut held := pool.acquire()!
	result := chan string{cap: 1}
	worker := spawn budget_test_waiter(mut pool, result)
	wait_for_budget_waiter(mut pool)
	assert pool.stats().wait_count == 1
	watch := time.new_stopwatch()
	if _ := pool.acquire() {
		assert false, 'a full wait queue must fail fast'
	} else {
		assert err.msg() == 'db: pool wait queue full', err.msg()
	}
	assert watch.elapsed() < 500 * time.millisecond
	assert pool.stats().wait_count == 1
	assert pool.stats().overload_count == 1
	held.close()!
	received := <-result
	assert received == '1'
	worker.wait()
	mut conn := pool.acquire()!
	conn.close()!
	stats := pool.stats()
	assert stats.wait_count == 0
	assert stats.overload_count == 1
}

fn test_pool_max_waiters_preserves_context_cancellation() {
	state := &BudgetTestState{}
	mut pool := new_pool(BudgetTestFactory{state}, max_open_conns: 1, max_waiters: 2)
	defer { pool.close() }
	mut held := pool.acquire()!
	result := chan string{cap: 1}
	worker := spawn budget_test_waiter(mut pool, result)
	wait_for_budget_waiter(mut pool)
	mut bg := context.background()
	mut ctx, cancel := context.with_timeout(mut bg, 30 * time.millisecond)
	defer { cancel() }
	if _ := pool.acquire_ctx(mut ctx) {
		assert false
	} else {
		assert err.msg() == 'context deadline exceeded', err.msg()
	}
	assert pool.stats().wait_count == 1
	assert pool.stats().overload_count == 0
	held.close()!
	received := <-result
	assert received == '1'
	worker.wait()
}

fn test_pool_finish_acquire_rejects_expired_lease_at_handoff() {
	state := &BudgetTestState{}
	mut pool := new_pool(BudgetTestFactory{state},
		max_open_conns:    1
		conn_max_lifetime: time.minute
	)
	defer { pool.close() }
	mut bg := context.background()
	mut first := pool.acquire()!
	pool.release(first)
	mut slot := pool.idle.pop()
	expired_lifetime := PoolSlot{
		driver:       slot.driver
		created_at:   time.now().add(-2 * time.minute)
		last_used_at: slot.last_used_at
		id:           slot.id
		state:        slot.state
	}
	if _ := pool.finish_acquire(expired_lifetime, mut bg) {
		assert false, 'expired lifetime lease must be rejected at handoff'
	} else {
		assert err.msg() == 'db: pool lease expired', err.msg()
	}
	assert state.closed == 1
	assert pool.stats().open_connections == 0

	pool.set_max_idle_time(time.minute)
	mut second := pool.acquire()!
	pool.release(second)
	slot = pool.idle.pop()
	expired_idle := PoolSlot{
		driver:       slot.driver
		created_at:   slot.created_at
		last_used_at: time.now().add(-2 * time.minute)
		id:           slot.id
		state:        slot.state
	}
	if _ := pool.finish_acquire(expired_idle, mut bg) {
		assert false, 'expired idle lease must be rejected at handoff'
	} else {
		assert err.msg() == 'db: pool lease expired', err.msg()
	}
	assert state.closed == 2
	assert pool.stats().open_connections == 0

	mut third := pool.acquire()!
	pool.release(third)
	slot = pool.idle.pop()
	pool.close()
	if _ := pool.finish_acquire(slot, mut bg) {
		assert false, 'closed pool must reject final handoff'
	} else {
		assert err.msg() == 'db: pool is closed', err.msg()
	}
	assert state.closed == 3
	assert pool.stats().open_connections == 0
}

fn test_pool_stage_timings_are_opt_in() {
	state := &BudgetTestState{ delay: 2 * time.millisecond }
	mut pool := new_pool(BudgetTestFactory{state},
		max_open_conns:      1
		max_idle_conns:      1
		track_stage_timings: true
	)
	defer { pool.close() }
	mut first := pool.acquire()!
	first.close()!
	mut second := pool.acquire()!
	second.close()!
	assert pool.stats().connect_ns >= 2 * time.millisecond
	assert pool.stats().validate_ns >= 2 * time.millisecond

	mut held := pool.acquire()!
	result := chan string{cap: 1}
	worker := spawn budget_test_waiter(mut pool, result)
	wait_for_budget_waiter(mut pool)
	time.sleep(5 * time.millisecond)
	held.close()!
	received := <-result
	assert received == '1'
	worker.wait()
	stats := pool.stats()
	assert stats.wait_ns >= 4 * time.millisecond
	assert stats.connect_ns > 0
	assert stats.validate_ns > 0
}

fn test_pool_default_stats_and_fifo_waiters_are_unchanged() {
	state := &BudgetTestState{ delay: time.millisecond }
	mut pool := new_pool(BudgetTestFactory{state}, max_open_conns: 1, max_idle_conns: 1)
	defer { pool.close() }
	initial := pool.stats()
	assert initial.overload_count == 0
	assert initial.wait_ns == 0 && initial.validate_ns == 0 && initial.connect_ns == 0

	mut held := pool.acquire()!
	mut results := [chan string{cap: 1}, chan string{cap: 1}, chan string{cap: 1}]
	mut workers := []thread{cap: 3}
	for i in 0 .. 3 {
		workers << spawn budget_test_waiter(mut pool, results[i])
		watch := time.new_stopwatch()
		for pool.stats().wait_count != i + 1 {
			assert watch.elapsed() < 5 * time.second, 'waiter did not enter the queue'
			time.sleep(time.millisecond)
		}
	}
	// Default acquirers have no budget and no queue cap, so waiting past any
	// short duration still succeeds in FIFO order.
	time.sleep(40 * time.millisecond)
	held.close()!
	for i in 0 .. 3 {
		received := <-results[i]
		assert received == '1'
		workers[i].wait()
	}
	stats := pool.stats()
	assert stats.wait_count == 0
	assert stats.overload_count == 0
	assert stats.wait_ns == 0 && stats.validate_ns == 0 && stats.connect_ns == 0
}

fn test_pool_idle_limit_does_not_expire_a_fresh_connection() ! {
	state := &BudgetTestState{ delay: time.millisecond }
	mut pool := new_pool(BudgetTestFactory{state},
		conn_max_idle_time: time.nanosecond
		acquire_budget:     100 * time.millisecond
	)
	defer { pool.close() }
	mut conn := pool.acquire()!
	assert state.opened == 1
	conn.close()!
}

struct SlowHandoffContext {
	context.EmptyContext
}

fn (ctx &SlowHandoffContext) err() IError {
	// Let even a fresh connection expire while finish_acquire checks cancellation.
	time.sleep(10 * time.millisecond)
	return none
}

fn test_new_connection_expiring_during_handoff_does_not_spin() {
	state := &BudgetTestState{}
	mut pool := new_pool(BudgetTestFactory{state},
		conn_max_lifetime: time.millisecond
		acquire_budget:    300 * time.millisecond
	)
	defer { pool.close() }
	mut ctx := context.Context(&SlowHandoffContext{})
	if _ := pool.acquire_ctx(mut ctx) {
		assert false, 'an expired connection must not be checked out'
	} else {
		assert err is ErrPoolLeaseExpired, err.msg()
	}
	assert state.opened == 1
	assert state.closed == 1
}

fn test_close_ctx_waits_for_physical_close_after_idle_detach() {
	state := &BudgetTestState{ block_close: true, release_close: chan bool{cap: 1} }
	mut pool := new_pool(BudgetTestFactory{ state: state }, max_idle_conns: 1)
	mut conn := pool.acquire()!
	conn.close()!
	assert pool.stats().idle == 1
	mut bg := context.background()
	mut ctx, cancel := context.with_timeout(mut bg, 50 * time.millisecond)
	defer { cancel() }
	pool.close_ctx(mut ctx) or {
		assert err.msg().contains('deadline')
		assert pool.stats().open_connections == 0
		state.release_close <- true
		pool.close_ctx(mut bg)!
		assert state.closed == 1
		return
	}
	assert false, 'the idle driver is still closing'
}

fn test_close_ctx_reports_driver_error_after_idle_or_borrowed_close() {
	for borrowed in [false, true] {
		state := &BudgetTestState{ fail_close_id: 1 }
		mut pool := new_pool(BudgetTestFactory{state})
		mut first := pool.acquire()!
		mut second := pool.acquire()!
		if borrowed {
			pool.close()
		}
		first.close()!
		second.close()!
		mut bg := context.background()
		for _ in 0 .. 2 {
			pool.close_ctx(mut bg) or {
				assert err.msg() == 'still open'
				assert state.closed == 1
				continue
			}
			assert false, 'the driver failed to close'
		}
	}
}
