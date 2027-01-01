module sync

import time

// Cond is a condition variable: waiters block on `wait` and are woken by
// `signal` (one waiter) or `broadcast` (all waiters). It is associated with
// an external Mutex, which `wait` releases while it blocks and reacquires
// before it returns.
@[heap]
pub struct Cond {
mut:
	// Externally provided mutex for shared resource protection
	mutex &Mutex
	// Internal lock for protecting wait queue access
	inner_mutex Mutex
	// Queue of waiting channels
	waiters []chan bool
}

// new_cond creates a condition variable associated with the given mutex.
pub fn new_cond(m &Mutex) &Cond {
	mut c := &Cond{
		mutex: m
	}
	// Initialize the embedded lock in place. Native mutexes must not be copied.
	c.inner_mutex.init()
	return c
}

// wait waits indefinitely for condition notification, holding no external
// lock while suspended and reacquiring it before returning.
// NOTE: Spurious wakeups are possible; always use in a loop:
// mutex.lock()
// for !condition {
//     cond.wait()
// }
// mutex.unlock()
@[direct_array_access]
pub fn (mut c Cond) wait() {
	c.wait_priv(-1)
}

// timed_wait waits for condition notification for at most `timeout`
// nanoseconds and reports whether a signal arrived. A non-positive timeout
// does not wait. Like `wait`, it releases the external mutex while waiting
// and reacquires it before returning. Check the condition in a loop to handle
// spurious wakeups.
@[direct_array_access]
pub fn (mut c Cond) timed_wait(timeout i64) bool {
	return c.wait_priv(timeout)
}

// wait_priv shares the waiter queue between the unbounded and bounded waits.
// A negative timeout blocks without a deadline; otherwise it waits up to
// `timeout` nanoseconds.
@[direct_array_access]
fn (mut c Cond) wait_priv(timeout i64) bool {
	// Create a channel for this waiting operation with capacity 1
	ch := chan bool{cap: 1}
	defer {
		ch.close()
	}

	// Add this channel to the waiters queue
	c.inner_mutex.lock()
	c.waiters << ch
	c.inner_mutex.unlock()

	// Release external lock and suspend
	c.mutex.unlock()
	mut signaled := false
	if timeout < 0 {
		_ := <-ch // Block until signaled
		signaled = true
	} else {
		select {
			_ := <-ch {
				signaled = true
			}
			time.Duration(timeout) {
			}
		}
	}

	c.inner_mutex.lock()
	for i := c.waiters.len - 1; i >= 0; i-- {
		if c.waiters[i] == ch {
			c.waiters.delete(i)
			break
		}
	}
	c.inner_mutex.unlock()
	// Re-acquire external lock before returning
	c.mutex.lock()
	return signaled
}

// signal wakes one waiting thread.
@[direct_array_access]
pub fn (mut c Cond) signal() {
	c.inner_mutex.lock()
	defer { c.inner_mutex.unlock() }
	if c.waiters.len > 0 {
		// Remove first waiter from queue
		mut waiter := c.waiters[0]
		c.waiters.delete(0)
		if !waiter.closed {
			waiter <- true // Wake up the thread
		}
	}
}

// broadcast wakes all waiting threads.
@[direct_array_access]
pub fn (mut c Cond) broadcast() {
	c.inner_mutex.lock()
	defer { c.inner_mutex.unlock() }
	// Release all waiting ch
	for i in 0 .. c.waiters.len {
		mut waiter := c.waiters[i]
		if !waiter.closed {
			waiter <- true // Wake up the thread
		}
	}
	c.waiters.clear()
}
