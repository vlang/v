module db

import context
import sync
import time

@[heap]
struct InterruptTestState {
mut:
	mu         &sync.Mutex = sync.new_mutex()
	interrupts int
	closed     int
	resets     int
	resume     chan bool = chan bool{cap: 1}
}

struct InterruptTestFactory {
	state &InterruptTestState
}

fn (factory InterruptTestFactory) connect() !&Driver {
	return &InterruptTestDriver{ state: factory.state }
}

@[heap]
struct InterruptTestDriver {
mut:
	state &InterruptTestState
}

fn (mut driver InterruptTestDriver) exec(_ string) ![]DriverRow {
	mut state := driver.state
	resume := state.resume
	select {
		_ := <-resume {
			return error('test: query interrupted')
		}
		5 * time.second {
			return [DriverRow{ vals: ['finished'], names: ['state'] }]
		}
	}
	return error('test: unreachable')
}

fn (mut driver InterruptTestDriver) exec_one(query string) !DriverRow {
	rows := driver.exec(query)!
	return rows[0]
}

fn (mut driver InterruptTestDriver) exec_param_many(query string, _ []string) ![]DriverRow {
	return driver.exec(query)
}

fn (mut driver InterruptTestDriver) validate() !bool {
	return true
}

fn (mut driver InterruptTestDriver) reset() ! {
	mut state := driver.state
	state.mu.lock()
	state.resets++
	state.mu.unlock()
}

fn (mut driver InterruptTestDriver) close() ! {
	mut state := driver.state
	state.mu.lock()
	state.closed++
	state.mu.unlock()
}

fn (mut driver InterruptTestDriver) interrupt() {
	mut state := driver.state
	state.mu.lock()
	state.interrupts++
	// The channel is buffered, so the second interrupt must not block.
	if state.interrupts == 1 {
		state.resume <- true
	}
	state.mu.unlock()
}

fn test_exec_ctx_interrupts_once_and_discards_the_connection() {
	state := &InterruptTestState{}
	mut pool := new_pool(InterruptTestFactory{ state: state },
		max_open_conns: 1
		max_idle_conns: 1
	)
	defer { pool.close() }
	mut database := &DB{ pool: pool }
	mut bg := context.background()
	mut ctx, cancel := context.with_timeout(mut bg, 50 * time.millisecond)
	defer { cancel() }
	if _ := database.exec_ctx(mut ctx, 'SELECT slow') {
		assert false, 'an interrupted query must not return rows'
	} else {
		assert err.msg() == 'context deadline exceeded', err.msg()
	}
	state.mu.lock()
	assert state.interrupts == 1
	assert state.closed == 1, 'the interrupted connection must be discarded, not reused'
	assert state.resets == 0, 'an interrupted connection must not be reset for reuse'
	state.mu.unlock()
	assert pool.stats().in_use == 0
}

fn test_discard_closes_the_physical_slot() {
	state := &InterruptTestState{}
	mut pool := new_pool(InterruptTestFactory{ state: state }, max_open_conns: 1)
	defer { pool.close() }
	mut conn := pool.acquire()!
	slot := conn.slot
	conn.discard()
	assert slot.closed, 'discard must release prepared statements on the physical slot'
	assert pool.stats().in_use == 0
}
