module db

import context
import sync
import time

// Conn is a checked-out pool handle. Closing any copy invalidates all copies of the handle.
// Released handles cannot reach a reused driver.
@[heap]
pub struct Conn {
	pool       &Pool
	created_at time.Time
	id         u64
	slot       &SlotState
	state      &ConnState = &ConnState{}
}

@[heap]
struct ConnState {
mut:
	mu     &sync.Mutex = sync.new_mutex()
	driver &Driver     = unsafe { nil }
}

fn (c &Conn) ensure_active() ! {
	if isnil(c.state.driver) { return error('db: connection is released') }
}

// exec executes query on this checked-out physical connection.
pub fn (mut c Conn) exec(query string) ![]DriverRow {
	c.state.mu.lock()
	defer { c.state.mu.unlock() }
	c.ensure_active()!
	return c.state.driver.exec(query)
}

// exec_nullable executes a plain or parameterized query with SQL NULL metadata.
pub fn (mut c Conn) exec_nullable(query string, params []string) ![]NullableRow {
	c.state.mu.lock()
	defer { c.state.mu.unlock() }
	c.ensure_active()!
	mut driver := c.state.driver
	if driver is NullableDriver {
		return driver.exec_nullable(query, params)
	}
	return error('db: driver does not support nullable queries')
}

// exec_one returns one row from this checked-out physical connection.
pub fn (mut c Conn) exec_one(query string) !DriverRow {
	c.state.mu.lock()
	defer { c.state.mu.unlock() }
	c.ensure_active()!
	return c.state.driver.exec_one(query)
}

// exec_param_many executes query with parameters on this connection.
pub fn (mut c Conn) exec_param_many(query string, params []string) ![]DriverRow {
	c.state.mu.lock()
	defer { c.state.mu.unlock() }
	c.ensure_active()!
	return c.state.driver.exec_param_many(query, params)
}

// wait_interruptible waits for the query worker or for context cancellation.
// On cancellation it interrupts the running statement and then waits for the
// worker, so no statement can still be running when the caller releases or
// discards the connection.
fn (mut c Conn) wait_interruptible(mut ctx context.Context, mut driver InterruptDriver, result chan InterruptResult) InterruptResult {
	done := ctx.done()
	select {
		received := <-result {
			if received.err !is none {
				return received
			}
			err := ctx.err()
			if err !is none {
				return InterruptResult{ err: err }
			}
			return received
		}
		_ := <-done {
			driver.interrupt()
			_ := <-result
			// The statement is interrupted, so the connection may hold a
			// partial result or an open transaction; never reuse it.
			c.discard_locked()
			err := ctx.err()
			if err !is none {
				return InterruptResult{ err: err }
			}
			return InterruptResult{ err: error('db: query interrupted') }
		}
	}
	return InterruptResult{ err: error('db: unreachable') }
}

// exec_ctx executes query on this connection and interrupts it if ctx is
// canceled while it runs. An interrupted connection is discarded instead of
// returned to its pool.
fn (mut c Conn) exec_ctx(mut ctx context.Context, query string) ![]DriverRow {
	c.state.mu.lock()
	defer { c.state.mu.unlock() }
	c.ensure_active()!
	check_context(mut ctx)!
	mut driver := c.state.driver
	if driver is InterruptDriver {
		result := chan InterruptResult{cap: 1}
		worker := spawn interrupt_exec_worker(driver, query, result)
		received := c.wait_interruptible(mut ctx, mut driver, result)
		worker.wait()
		if received.err !is none {
			return received.err
		}
		return received.rows
	}
	return driver.exec(query)
}

// exec_one_ctx returns one row like exec_one and interrupts the query if ctx is
// canceled while it runs. An interrupted connection is discarded.
fn (mut c Conn) exec_one_ctx(mut ctx context.Context, query string) !DriverRow {
	c.state.mu.lock()
	defer { c.state.mu.unlock() }
	c.ensure_active()!
	check_context(mut ctx)!
	mut driver := c.state.driver
	if driver is InterruptDriver {
		result := chan InterruptResult{cap: 1}
		worker := spawn interrupt_exec_one_worker(driver, query, result)
		received := c.wait_interruptible(mut ctx, mut driver, result)
		worker.wait()
		if received.err !is none {
			return received.err
		}
		return received.rows[0]
	}
	return driver.exec_one(query)
}

// exec_param_many_ctx executes a parameterized query and interrupts it if ctx
// is canceled while it runs. An interrupted connection is discarded.
fn (mut c Conn) exec_param_many_ctx(mut ctx context.Context, query string, params []string) ![]DriverRow {
	c.state.mu.lock()
	defer { c.state.mu.unlock() }
	c.ensure_active()!
	check_context(mut ctx)!
	mut driver := c.state.driver
	if driver is InterruptDriver {
		result := chan InterruptResult{cap: 1}
		worker := spawn interrupt_exec_param_many_worker(driver, query, params, result)
		received := c.wait_interruptible(mut ctx, mut driver, result)
		worker.wait()
		if received.err !is none {
			return received.err
		}
		return received.rows
	}
	return driver.exec_param_many(query, params)
}

// validate checks whether this checked-out connection is usable.
pub fn (mut c Conn) validate() !bool {
	c.state.mu.lock()
	defer { c.state.mu.unlock() }
	c.ensure_active()!
	return c.state.driver.validate()
}

// reset invokes the driver's backend-defined reset for this checked-out connection.
// Finish manual transactions and any required session cleanup before releasing it.
pub fn (mut c Conn) reset() ! {
	c.state.mu.lock()
	defer { c.state.mu.unlock() }
	c.ensure_active()!
	c.state.driver.reset()!
}

// close returns the connection to its pool and invalidates every copy of this handle.
pub fn (mut c Conn) close() ! {
	mut p := c.pool
	p.release(c)
}
