module db

import context
import sync
import time

// DriverFactory opens independent physical connections for a Pool.
pub interface DriverFactory {
	connect() !&Driver
}

// PoolConfig sets connection limits and optional admission controls.
// Zero max_open_conns, acquire_budget, or max_waiters means unlimited.
// Zero conn_max_lifetime or conn_max_idle_time disables that expiration.
// Stage timings are accumulated only when track_stage_timings is true.
@[params]
pub struct PoolConfig {
pub:
	max_open_conns      int
	max_idle_conns      int = 2
	conn_max_lifetime   time.Duration
	conn_max_idle_time  time.Duration
	acquire_budget      time.Duration
	max_waiters         int
	track_stage_timings bool
}

// PoolStats describes physical connections, callers waiting for capacity,
// wait-queue overload rejections, and opt-in acquisition stage timings in
// nanoseconds. Stage timings stay zero unless track_stage_timings is enabled.
pub struct PoolStats {
pub:
	max_open_connections int
	open_connections     int
	in_use               int
	idle                 int
	wait_count           int
	overload_count       int
	wait_ns              i64
	validate_ns          i64
	connect_ns           i64
}

// ErrPoolLeaseExpired reports a slot that expired between checkout and the
// final handoff. Acquisition retries only for reused slots.
struct ErrPoolLeaseExpired {
	Error
}

fn (err ErrPoolLeaseExpired) msg() string {
	return 'db: pool lease expired'
}

struct PoolSlot {
	driver       &Driver = unsafe { nil }
	created_at   time.Time
	last_used_at time.Time
	id           u64
	state        &SlotState = unsafe { nil }
}

// PoolWaiter is one caller queued for pool capacity. ch receives either a
// connection or an empty slot that asks the waiter to retry. Cancellation
// removes the waiter from the queue under the pool lock.
struct PoolWaiter {
	ch chan PoolSlot
}

// Pool manages independent Driver connections supplied by a DriverFactory.
@[heap]
pub struct Pool {
	factory DriverFactory
mut:
	mu         &sync.Mutex = sync.new_mutex()
	idle       []PoolSlot
	waiters    []&PoolWaiter
	open_count int
	// Includes reserved opens and detached slots until driver.close returns.
	live_count          int
	drained             chan bool
	close_err           IError = none
	next_slot_id        u64
	next_stmt_id        u64
	max_open            int
	max_idle            int
	max_lifetime        time.Duration
	max_idle_time       time.Duration
	acquire_budget      time.Duration
	max_waiters         int
	track_stage_timings bool
	overload_count      int
	wait_ns             i64
	validate_ns         i64
	connect_ns          i64
	closed              bool
}

// new_pool creates a pool without opening a physical connection.
pub fn new_pool(factory DriverFactory, cfg PoolConfig) &Pool {
	return &Pool{
		factory:             factory
		max_open:            if cfg.max_open_conns < 0 { 0 } else { cfg.max_open_conns }
		max_idle:            if cfg.max_idle_conns < 0 { 0 } else { cfg.max_idle_conns }
		max_lifetime:        cfg.conn_max_lifetime
		max_idle_time:       cfg.conn_max_idle_time
		acquire_budget:      if cfg.acquire_budget < 0 { 0 } else { cfg.acquire_budget }
		max_waiters:         if cfg.max_waiters < 0 { 0 } else { cfg.max_waiters }
		track_stage_timings: cfg.track_stage_timings
	}
}

fn pool_slot_expired(slot PoolSlot, lifetime time.Duration) bool {
	return lifetime > 0 && time.since(slot.created_at) >= lifetime
}

fn pool_slot_idle_expired(slot PoolSlot, idle_time time.Duration) bool {
	return idle_time > 0 && time.since(slot.last_used_at) >= idle_time
}

// take_expired_idle must be called with mu locked. It removes every idle slot
// whose lifetime or idle time has run out and returns them for closing after
// unlock. The idle stack is LIFO, so slots below the top would otherwise never
// be checked while there is traffic.
fn (mut p Pool) take_expired_idle() []PoolSlot {
	if p.idle.len == 0 || (p.max_lifetime <= 0 && p.max_idle_time <= 0) {
		return []PoolSlot{}
	}
	mut expired := []PoolSlot{}
	mut keep := []PoolSlot{cap: p.idle.len}
	for slot in p.idle {
		if pool_slot_expired(slot, p.max_lifetime) || pool_slot_idle_expired(slot, p.max_idle_time) {
			expired << slot
		} else {
			keep << slot
		}
	}
	if expired.len > 0 {
		p.idle = keep
		p.open_count -= expired.len
		p.wake_waiters()
	}
	return expired
}

// Closing a prepared statement can issue a command on the connection.
// Serialize it with the driver, including validation and cleanup between
// leases. The pool mutex must not be held while waiting on a driver.
fn pool_validate_slot(slot PoolSlot) bool {
	mut state := slot.state
	state.mu.lock()
	defer { state.mu.unlock() }
	mut driver := slot.driver
	return driver.validate() or { false }
}

fn (mut p Pool) close_slot(slot PoolSlot) {
	mut state := slot.state
	if !isnil(state) {
		state.mu.lock()
		defer { state.mu.unlock() }
		p.close_slot_locked(slot)
		return
	}
	p.close_slot_locked(slot)
}

fn (mut p Pool) close_slot_locked(slot PoolSlot) {
	// Prepared statements belong to the physical connection, so release them
	// before the driver closes it.
	if !isnil(slot.state) {
		mut state := slot.state
		state.close_all_locked()
	}
	mut driver := slot.driver
	driver.close() or {
		p.mu.lock()
		if p.close_err is none {
			p.close_err = err
		}
		p.mu.unlock()
	}
}

// new_stmt_id returns a process-unique id for a pooled statement.
fn (mut p Pool) new_stmt_id() u64 {
	p.mu.lock()
	defer { p.mu.unlock() }
	p.next_stmt_id++
	return p.next_stmt_id
}

// wake_waiters must be called with mu locked. A nil slot means retry acquisition.
fn (mut p Pool) wake_waiters() {
	for waiter in p.waiters {
		waiter.ch <- PoolSlot{}
	}
	p.waiters = []&PoolWaiter{}
}

// The record_* helpers accumulate opt-in stage timings under mu. They do no
// locking when track_stage_timings is off, leaving default stats unchanged.
fn (mut p Pool) record_wait(watch time.StopWatch) {
	if !p.track_stage_timings { return }
	p.mu.lock()
	p.wait_ns += watch.elapsed()
	p.mu.unlock()
}

fn (mut p Pool) record_validate(watch time.StopWatch) {
	if !p.track_stage_timings { return }
	p.mu.lock()
	p.validate_ns += watch.elapsed()
	p.mu.unlock()
}

fn (mut p Pool) record_connect(watch time.StopWatch) {
	if !p.track_stage_timings { return }
	p.mu.lock()
	p.connect_ns += watch.elapsed()
	p.mu.unlock()
}

// check_context returns the context's cancellation error, if any.
fn check_context(mut ctx context.Context) ! {
	err := ctx.err()
	if err !is none {
		return err
	}
}

fn (mut p Pool) discard(slot PoolSlot) {
	p.close_slot(slot)
	p.note_discard()
}

fn (mut p Pool) note_discard() {
	p.mu.lock()
	p.open_count--
	p.finish_closing(1)
	p.wake_waiters()
	p.mu.unlock()
}

fn (p &Pool) wrap(slot PoolSlot) &Conn {
	return &Conn{
		state:      &ConnState{
			mu:     slot.state.mu
			driver: slot.driver
		}
		pool:       p
		created_at: slot.created_at
		id:         slot.id
		slot:       slot.state
	}
}

// acquire returns a fresh handle, waiting when the physical connection limit is reached.
// Reused connections are validated before they are handed to the caller.
// It blocks on p.mu, driver connect/validate, and a waiter channel; without
// PoolConfig.acquire_budget the wait is unbounded. Use acquire_ctx for a
// cancellable or deadline-bounded acquire.
pub fn (mut p Pool) acquire() !&Conn {
	mut ctx := context.background()
	return p.acquire_ctx(mut ctx)
}

// acquire_ctx stops waiting for capacity or checkout when the context is
// canceled or its deadline passes. The pool's acquire_budget also bounds
// this wait. With max_waiters set, excess callers get "db: pool wait queue full".
// It blocks on p.mu, driver connect/validate, and a waiter channel / select;
// the wait is bounded by ctx, acquire_budget, or max_waiters, but an individual
// driver connect or validate call has no timeout of its own.
// Context-aware exec methods can also interrupt a running query if the driver
// implements InterruptDriver.
pub fn (mut p Pool) acquire_ctx(mut ctx context.Context) !&Conn {
	budget := time.new_stopwatch()
	for {
		check_context(mut ctx)!
		if p.acquire_budget > 0 && budget.elapsed() >= p.acquire_budget {
			return error('db: pool acquire budget exceeded')
		}
		p.mu.lock()
		if p.closed {
			p.mu.unlock()
			return error('db: pool is closed')
		}
		expired := p.take_expired_idle()
		if expired.len > 0 {
			p.mu.unlock()
			p.close_detached(expired)
			continue
		}
		if p.idle.len > 0 {
			slot := p.idle.pop()
			lifetime := p.max_lifetime
			idle_time := p.max_idle_time
			p.mu.unlock()
			validate_watch := time.new_stopwatch()
			valid := pool_validate_slot(slot)
			p.record_validate(validate_watch)
			if !valid || pool_slot_expired(slot, lifetime)
				|| pool_slot_idle_expired(slot, idle_time) {
				p.discard(slot)
				continue
			}
			p.mu.lock()
			closed := p.closed
			p.mu.unlock()
			if closed {
				p.discard(slot)
				return error('db: pool is closed')
			}
			conn := p.finish_acquire(slot, mut ctx) or {
				if err is ErrPoolLeaseExpired { continue }
				return err
			}
			if p.acquire_budget > 0 && budget.elapsed() >= p.acquire_budget {
				conn.close() or {}
				return error('db: pool acquire budget exceeded')
			}
			return conn
		}
		if p.max_open == 0 || p.open_count < p.max_open {
			p.open_count++
			p.live_count++
			p.next_slot_id++
			slot_id := p.next_slot_id
			p.mu.unlock()
			connect_watch := time.new_stopwatch()
			driver := p.factory.connect() or {
				p.record_connect(connect_watch)
				p.note_discard()
				return err
			}
			p.record_connect(connect_watch)
			if isnil(driver) {
				p.note_discard()
				return error('db: driver factory returned a nil connection')
			}
			slot := PoolSlot{
				driver:     driver
				created_at: time.now()
				id:         slot_id
				state:      &SlotState{}
			}
			p.mu.lock()
			closed := p.closed
			p.mu.unlock()
			if closed {
				p.discard(slot)
				return error('db: pool is closed')
			}
			// A fresh connection already exceeded its lifetime. Reconnecting here
			// could spin forever when the lifetime is shorter than checkout.
			conn := p.finish_acquire(slot, mut ctx)!
			if p.acquire_budget > 0 && budget.elapsed() >= p.acquire_budget {
				conn.close() or {}
				return error('db: pool acquire budget exceeded')
			}
			return conn
		}
		if p.max_waiters > 0 && p.waiters.len >= p.max_waiters {
			p.overload_count++
			p.mu.unlock()
			return error('db: pool wait queue full')
		}
		waiter := &PoolWaiter{
			ch: chan PoolSlot{cap: 1}
		}
		p.waiters << waiter
		p.mu.unlock()
		done := ctx.done()
		mut slot := PoolSlot{}
		mut canceled := false
		mut budget_exceeded := false
		wait_watch := time.new_stopwatch()
		if p.acquire_budget > 0 {
			remaining := p.acquire_budget - budget.elapsed()
			if remaining > 0 {
				select {
					received := <-waiter.ch {
						slot = received
					}
					_ := <-done {
						canceled = true
					}
					remaining {
						budget_exceeded = true
					}
				}
			} else {
				budget_exceeded = true
			}
		} else {
			select {
				received := <-waiter.ch {
					slot = received
				}
				_ := <-done {
					canceled = true
				}
			}
		}
		p.record_wait(wait_watch)
		if canceled {
			p.abandon(waiter)
			check_context(mut ctx)!
			return error('db: acquire canceled')
		}
		if budget_exceeded {
			p.abandon(waiter)
			check_context(mut ctx)!
			return error('db: pool acquire budget exceeded')
		}
		if !isnil(slot.driver) {
			validate_watch := time.new_stopwatch()
			valid := pool_validate_slot(slot)
			p.record_validate(validate_watch)
			p.mu.lock()
			closed := p.closed
			lifetime := p.max_lifetime
			idle_time := p.max_idle_time
			p.mu.unlock()
			if !valid || closed || pool_slot_expired(slot, lifetime)
				|| pool_slot_idle_expired(slot, idle_time) {
				p.discard(slot)
				if closed { return error('db: pool is closed') }
				continue
			}
			conn := p.finish_acquire(slot, mut ctx) or {
				if err is ErrPoolLeaseExpired { continue }
				return err
			}
			if p.acquire_budget > 0 && budget.elapsed() >= p.acquire_budget {
				conn.close() or {}
				return error('db: pool acquire budget exceeded')
			}
			return conn
		}
	}
	return error('db: unreachable')
}

// finish_acquire returns a checked-out handle unless ctx was canceled during
// checkout, in which case the connection goes back to the pool first. It
// re-checks lifetime, idle expiration, and closed state immediately before
// handoff. Expired slots are discarded and reported as ErrPoolLeaseExpired.
fn (mut p Pool) finish_acquire(slot PoolSlot, mut ctx context.Context) !&Conn {
	err := ctx.err()
	if err !is none {
		mut conn := p.wrap(slot)
		p.release(conn)
		return err
	}
	p.mu.lock()
	closed := p.closed
	// Only a returned connection has spent time idle. New slots have no last use.
	expired := pool_slot_expired(slot, p.max_lifetime)
		|| (!slot.last_used_at.is_zero() && pool_slot_idle_expired(slot, p.max_idle_time))
	p.mu.unlock()
	if closed || expired {
		p.discard(slot)
		if closed { return error('db: pool is closed') }
		return ErrPoolLeaseExpired{}
	}
	return p.wrap(slot)
}

// release detaches the handle, resets its session, and returns or closes the connection.
// Releasing a handle again is harmless; handles belonging to another pool are ignored.
// It blocks on state.mu and p.mu; the wait is unbounded and has no try_ variant.
pub fn (mut p Pool) release(conn &Conn) {
	if isnil(conn) {
		return
	}
	mut state := conn.state
	state.mu.lock()
	if isnil(state.driver) || conn.pool != p {
		state.mu.unlock()
		return
	}
	slot := PoolSlot{
		driver:       state.driver
		created_at:   conn.created_at
		last_used_at: time.now()
		id:           conn.id
		state:        conn.slot
	}
	state.driver = unsafe { nil }
	mut driver := slot.driver
	driver.reset() or {
		state.mu.unlock()
		p.discard(slot)
		return
	}
	state.mu.unlock()
	p.return_slot(slot)
}

// return_slot hands an already reset connection to a waiter, keeps it idle, or
// closes it when the pool is closed, shrunk, or out of idle capacity.
fn (mut p Pool) return_slot(slot PoolSlot) {
	p.mu.lock()
	expired := p.take_expired_idle()
	defer {
		p.close_detached(expired)
	}
	if p.closed || pool_slot_expired(slot, p.max_lifetime)
		|| pool_slot_idle_expired(slot, p.max_idle_time)
		|| (p.max_open > 0 && p.open_count > p.max_open) {
		p.mu.unlock()
		p.discard(slot)
		return
	}
	if p.waiters.len > 0 {
		waiter := p.waiters[0]
		p.waiters.delete(0)
		waiter.ch <- slot
		p.mu.unlock()
		return
	}
	if p.idle.len >= p.max_idle {
		p.mu.unlock()
		p.discard(slot)
		return
	}
	p.idle << slot
	p.mu.unlock()
}

// abandon removes a canceled waiter from the queue. A releaser may deliver a
// connection before the cancellation is observed; that connection is returned
// to the pool instead of being leaked.
fn (mut p Pool) abandon(waiter &PoolWaiter) {
	p.mu.lock()
	mut index := -1
	for i, queued in p.waiters {
		if queued == waiter {
			index = i
			break
		}
	}
	if index >= 0 {
		p.waiters.delete(index)
	}
	mut slot := PoolSlot{}
	delivered := waiter.ch.try_pop(mut slot) == .success
	p.mu.unlock()
	if delivered && !isnil(slot.driver) {
		p.return_slot(slot)
	}
}

// close stops acquisition, wakes waiting callers, and closes idle connections.
// Checked-out connections close when released; close is idempotent.
// It blocks on p.mu and on each idle driver's close; the wait is unbounded.
pub fn (mut p Pool) close() {
	p.close_detached(p.begin_close())
}

// close_ctx stops acquisition and waits for physical closes, including borrowed
// connections. It returns the first driver close error recorded by the pool.
// Cancellation stops only this wait. The pool stays closed.
pub fn (mut p Pool) close_ctx(mut ctx context.Context) ! {
	slots := p.begin_close()
	if slots.len > 0 {
		spawn p.close_detached(slots)
	}
	check_context(mut ctx)!
	done := ctx.done()
	select {
		_ := <-p.drained {
			p.mu.lock()
			close_err := p.close_err
			p.mu.unlock()
			if close_err !is none {
				return close_err
			}
		}
		_ := <-done {
			check_context(mut ctx)!
		}
	}
}

fn (mut p Pool) begin_close() []PoolSlot {
	p.mu.lock()
	defer { p.mu.unlock() }
	if p.closed { return []PoolSlot{} }
	p.closed = true
	slots := p.idle.clone()
	p.open_count -= slots.len
	p.idle = []PoolSlot{}
	for waiter in p.waiters { waiter.ch.close() }
	p.waiters = []&PoolWaiter{}
	p.finish_closing(0)
	return slots
}

// finish_closing runs under mu. Only the transition to a closed, empty pool signals.
fn (mut p Pool) finish_closing(count int) {
	p.live_count -= count
	if p.closed && p.live_count == 0 {
		p.drained.close()
	}
}

fn (mut p Pool) close_detached(slots []PoolSlot) {
	if slots.len == 0 { return }
	for slot in slots { p.close_slot(slot) }
	p.mu.lock()
	p.finish_closing(slots.len)
	p.mu.unlock()
}

// stats returns a consistent snapshot of the pool's counters.
// It blocks on p.mu until acquired; the wait is unbounded.
pub fn (mut p Pool) stats() PoolStats {
	p.mu.lock()
	defer { p.mu.unlock() }
	return PoolStats{
		max_open_connections: p.max_open
		open_connections:     p.open_count
		in_use:               p.open_count - p.idle.len
		idle:                 p.idle.len
		wait_count:           p.waiters.len
		overload_count:       p.overload_count
		wait_ns:              p.wait_ns
		validate_ns:          p.validate_ns
		connect_ns:           p.connect_ns
	}
}

// set_max_open changes capacity; negative values mean unlimited.
pub fn (mut p Pool) set_max_open(n int) {
	p.mu.lock()
	p.max_open = if n < 0 { 0 } else { n }
	mut excess := []PoolSlot{}
	for p.max_open > 0 && p.open_count > p.max_open && p.idle.len > 0 {
		excess << p.idle.pop()
		p.open_count--
	}
	p.wake_waiters()
	p.mu.unlock()
	p.close_detached(excess)
}

// set_max_idle changes the idle connection limit; zero retains no idle connections.
pub fn (mut p Pool) set_max_idle(n int) {
	p.mu.lock()
	p.max_idle = if n < 0 { 0 } else { n }
	mut excess := []PoolSlot{}
	for p.idle.len > p.max_idle {
		excess << p.idle.pop()
		p.open_count--
	}
	p.mu.unlock()
	p.close_detached(excess)
}

// set_max_lifetime changes connection lifetime; nonpositive values disable expiration.
// Already expired idle connections are closed immediately.
pub fn (mut p Pool) set_max_lifetime(d time.Duration) {
	p.mu.lock()
	p.max_lifetime = d
	expired := p.take_expired_idle()
	p.mu.unlock()
	p.close_detached(expired)
}

// set_max_idle_time changes how long a connection may stay idle before it is
// closed instead of reused; nonpositive values disable expiration. Already
// expired idle connections are closed immediately.
pub fn (mut p Pool) set_max_idle_time(d time.Duration) {
	p.mu.lock()
	p.max_idle_time = d
	expired := p.take_expired_idle()
	p.mu.unlock()
	p.close_detached(expired)
}
