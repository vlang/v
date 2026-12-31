module db

import context
import time

fn wait_for_context_waiter(mut pool Pool) {
	watch := time.new_stopwatch()
	for pool.stats().wait_count == 0 {
		assert watch.elapsed() < 5 * time.second, 'waiter did not enter pool'
		time.sleep(time.millisecond)
	}
}

fn acquire_ctx_worker(mut pool Pool, result chan string) {
	mut ctx := context.background()
	mut conn := pool.acquire_ctx(mut ctx) or {
		result <- err.msg()
		return
	}
	row := conn.exec_one('SELECT 1 AS n') or { panic(err) }
	result <- row.val(0)
	conn.close() or { panic(err) }
}

fn test_exec_ctx_runs_queries_with_a_live_context() {
	mut database := open_pooled(DriverConfig{ kind: .sqlite, path: ':memory:' },
		max_open_conns: 1
		max_idle_conns: 1
	)
	defer { database.close() or {} }
	mut ctx := context.background()
	database.exec_ctx(mut ctx, 'CREATE TABLE users (name TEXT)')!
	database.exec_param_many_ctx(mut ctx, 'INSERT INTO users (name) VALUES (?)', ['alice'])!
	assert database.exec_one_ctx(mut ctx, 'SELECT name FROM users')!.val(0) == 'alice'
}

// slow_recursive_query takes far longer than the test timeouts below, so the
// context always expires while SQLite is still stepping it. Without an
// interrupt hook it runs to completion instead of aborting.
const slow_recursive_query = 'WITH RECURSIVE cnt(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM cnt LIMIT 5000000) SELECT sum(x) FROM cnt'

fn test_exec_ctx_interrupts_a_running_query() {
	mut database := open_pooled(DriverConfig{ kind: .sqlite, path: ':memory:' },
		max_open_conns: 1
		max_idle_conns: 1
	)
	defer { database.close() or {} }
	mut bg := context.background()
	mut ctx, cancel := context.with_timeout(mut bg, 20 * time.millisecond)
	defer { cancel() }
	start := time.now()
	if _ := database.exec_ctx(mut ctx, slow_recursive_query) {
		assert false, 'an interrupted query must not return rows'
	} else {
		assert err.msg() == 'context deadline exceeded', err.msg()
	}
	elapsed := time.since(start)
	assert elapsed < 5 * time.second, 'query was not interrupted promptly: ${elapsed}'
	stats := database.stats()
	assert stats.in_use == 0
	// The interrupted connection is discarded, and the pool opens a fresh one.
	rows := database.exec('SELECT 1 AS n')!
	assert rows[0].val(0) == '1'
}

fn test_exec_one_ctx_interrupts_a_running_query() {
	mut database := open_pooled(DriverConfig{ kind: .sqlite, path: ':memory:' },
		max_open_conns: 1
	)
	defer { database.close() or {} }
	mut bg := context.background()
	mut ctx, cancel := context.with_timeout(mut bg, 20 * time.millisecond)
	defer { cancel() }
	if _ := database.exec_one_ctx(mut ctx, slow_recursive_query) {
		assert false, 'an interrupted query must not return a row'
	} else {
		assert err.msg() == 'context deadline exceeded', err.msg()
	}
	assert database.stats().in_use == 0
	database.exec('SELECT 1')!
}

fn test_exec_param_many_ctx_interrupts_a_running_query() {
	mut database := open_pooled(DriverConfig{ kind: .sqlite, path: ':memory:' },
		max_open_conns: 1
	)
	defer { database.close() or {} }
	mut bg := context.background()
	mut ctx, cancel := context.with_timeout(mut bg, 20 * time.millisecond)
	defer { cancel() }
	query := 'WITH RECURSIVE cnt(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM cnt LIMIT ?) SELECT sum(x) FROM cnt'
	if _ := database.exec_param_many_ctx(mut ctx, query, ['5000000']) {
		assert false, 'an interrupted query must not return rows'
	} else {
		assert err.msg() == 'context deadline exceeded', err.msg()
	}
	assert database.stats().in_use == 0
	database.exec('SELECT 1')!
}

fn test_pool_acquire_ctx_times_out_waiting_and_removes_the_waiter() {
	mut database := open_pooled(DriverConfig{ kind: .sqlite, path: ':memory:' },
		max_open_conns: 1
		max_idle_conns: 0
	)
	defer { database.close() or {} }
	mut held := database.acquire()!
	mut bg := context.background()
	mut ctx, cancel := context.with_timeout(mut bg, 40 * time.millisecond)
	defer { cancel() }
	if _ := database.acquire_ctx(mut ctx) {
		assert false, 'acquire_ctx must fail after its timeout'
	} else {
		assert err.msg() == 'context deadline exceeded', err.msg()
	}
	assert database.stats().wait_count == 0
	held.close()!
	// The pool must still be usable: a leaked checkout would exhaust capacity.
	mut retry_ctx, retry_cancel := context.with_timeout(mut bg, time.second)
	defer { retry_cancel() }
	mut conn := database.acquire_ctx(mut retry_ctx)!
	conn.close()!
}

fn test_acquire_ctx_canceled_before_checkout_does_not_connect() {
	mut database := open_pooled(DriverConfig{ kind: .sqlite, path: ':memory:' },
		max_open_conns: 1
	)
	defer { database.close() or {} }
	mut bg := context.background()
	mut ctx, cancel := context.with_cancel(mut bg)
	cancel()
	if _ := database.acquire_ctx(mut ctx) {
		assert false
	} else {
		assert err.msg() == 'context canceled'
	}
	assert database.stats().open_connections == 0
}

fn test_exec_ctx_canceled_before_checkout_does_not_connect() {
	mut database := open_pooled(DriverConfig{ kind: .sqlite, path: ':memory:' },
		max_open_conns: 1
	)
	defer { database.close() or {} }
	mut bg := context.background()
	mut ctx, cancel := context.with_cancel(mut bg)
	cancel()
	if _ := database.exec_ctx(mut ctx, 'SELECT 1') {
		assert false
	} else {
		assert err.msg() == 'context canceled'
	}
	assert database.stats().open_connections == 0
}

fn test_pool_acquire_ctx_waiter_is_woken_by_release() {
	mut database := open_pooled(DriverConfig{ kind: .sqlite, path: ':memory:' },
		max_open_conns: 1
	)
	defer { database.close() or {} }
	mut pool := database.pool
	mut first := pool.acquire()!
	result := chan string{cap: 1}
	worker := spawn acquire_ctx_worker(mut pool, result)
	wait_for_context_waiter(mut pool)
	first.close()!
	mut received := ''
	select {
		r := <-result {
			received = r
		}
		5 * time.second {
			received = 'timeout'
		}
	}
	assert received == '1'
	worker.wait()
}

fn test_pool_abandon_returns_a_slot_delivered_during_cancellation() {
	mut pool := new_pool(ConfigDriverFactory{ config: DriverConfig{ kind: .sqlite, path: ':memory:' } },
		max_open_conns: 1
		max_idle_conns: 1
	)
	defer { pool.close() }
	mut conn := pool.acquire()!
	pool.release(conn)
	// A releaser popped the waiter and delivered this slot just as the waiter
	// observed cancellation; the slot must not be lost.
	slot := pool.idle.pop()
	waiter := &PoolWaiter{
		ch: chan PoolSlot{cap: 1}
	}
	waiter.ch <- slot
	pool.abandon(waiter)
	stats := pool.stats()
	assert stats.idle == 1
	assert stats.open_connections == 1
	assert stats.in_use == 0
	// Without a delivered slot, abandon only removes the queue entry.
	queued := &PoolWaiter{
		ch: chan PoolSlot{cap: 1}
	}
	pool.waiters << queued
	pool.abandon(queued)
	assert pool.stats().wait_count == 0
	mut again := pool.acquire()!
	again.close()!
}

fn test_pool_finish_acquire_releases_a_slot_when_context_is_canceled() {
	mut pool := new_pool(ConfigDriverFactory{ config: DriverConfig{ kind: .sqlite, path: ':memory:' } },
		max_open_conns: 1
		max_idle_conns: 1
	)
	defer { pool.close() }
	mut conn := pool.acquire()!
	pool.release(conn)
	slot := pool.idle.pop()
	mut bg := context.background()
	mut ctx, cancel := context.with_cancel(mut bg)
	cancel()
	if _ := pool.finish_acquire(slot, mut ctx) {
		assert false
	} else {
		assert err.msg() == 'context canceled'
	}
	stats := pool.stats()
	assert stats.idle == 1
	assert stats.in_use == 0
}

fn test_close_ctx_stops_acquisition_and_can_resume_waiting() {
	mut database := open_pooled(DriverConfig{ kind: .sqlite, path: ':memory:' }, max_open_conns: 1)
	mut held := database.acquire()!
	mut bg := context.background()
	mut ctx, cancel := context.with_timeout(mut bg, 50 * time.millisecond)
	defer { cancel() }
	database.close_ctx(mut ctx) or {
		assert err.msg().contains('deadline')
		assert database.stats().in_use == 1
		if _ := database.acquire() {
			assert false
		} else {
			assert err.msg().contains('closed')
		}
		held.close()!
		database.close_ctx(mut bg)!
		database.close()!
		assert database.stats().open_connections == 0
		return
	}
	assert false, 'the checked out connection must keep close_ctx waiting'
}
