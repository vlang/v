module sync

import time

fn test_cond_timed_wait_timeout_and_signal() {
	mut m := new_mutex()
	mut c := new_cond(m)
	m.lock()
	start := time.now()
	assert !c.timed_wait(2_000_000), 'an un-signaled timed_wait must expire'
	assert time.since(start) >= 1 * time.millisecond
	assert c.waiters.len == 0, 'a timed out waiter must leave the queue'
	m.unlock()

	// The worker can only acquire the external mutex if timed_wait released it.
	m.lock()
	ready := chan bool{cap: 1}
	worker := spawn fn (c &Cond, m &Mutex, ready chan bool) {
		<-ready
		m.lock()
		m.unlock()
		c.signal()
	}(c, m, ready)
	ready <- true
	assert c.timed_wait(5_000_000_000), 'signal must wake timed_wait'
	worker.wait()
	assert c.waiters.len == 0, 'a signaled waiter must leave the queue'
	m.unlock()
}

fn test_latch_try_wait_and_timed_wait() {
	mut open := new_latch(0)
	assert open.try_wait()
	assert open.timed_wait(0)

	mut l := new_latch(2)
	assert !l.try_wait(), 'a new latch with a positive count is closed'
	assert !l.timed_wait(1_000_000), 'timed_wait must report expiration'
	l.count_down()
	assert !l.try_wait()
	worker := spawn fn (l &Latch) {
		l.count_down()
	}(l)
	assert l.timed_wait(5_000_000_000), 'timed_wait must observe the countdown'
	worker.wait()
	assert l.try_wait(), 'an open latch must be reported by try_wait'
	assert l.timed_wait(0)
	l.wait()
}

fn test_stamped_lock_try_locks() {
	mut l := new_stamped_lock()
	assert l.try_write_lock()
	assert !l.try_read_lock(), 'a reader cannot enter while a writer holds the lock'
	assert !l.try_write_lock(), 'a second writer cannot enter'
	l.write_unlock()

	assert l.try_read_lock()
	assert l.try_read_lock(), 'read locks are shared'
	assert !l.try_write_lock(), 'a writer cannot enter while readers hold the lock'
	l.read_unlock()
	assert !l.try_write_lock()
	l.read_unlock()

	assert l.try_write_lock()
	l.write_unlock()
}

fn test_parker_try_park() {
	mut p := new_parker()
	tid := thread_id()
	assert !p.try_park(), 'try_park must not wait for an unpark'
	p.unpark(tid)
	p.unpark(tid)
	assert p.try_park(), 'a stored permit must be consumable by try_park'
	assert !p.try_park(), 'repeated unparks coalesce into one permit'
}
