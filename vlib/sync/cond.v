module sync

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
	// Queue of waiting semaphores
	waiters []&Semaphore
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

// wait waits for condition notification.
// NOTE: Spurious wakeups are possible; always use in a loop:
// mutex.lock()
// for !condition {
//     cond.wait()
// }
// mutex.unlock()
@[direct_array_access; manualfree]
pub fn (mut c Cond) wait() {
	mut waiter := new_semaphore()

	// Add this waiter to the queue before releasing the external lock
	c.inner_mutex.lock()
	c.waiters << waiter
	c.inner_mutex.unlock()

	// Release external lock and suspend
	c.mutex.unlock()
	waiter.wait()

	// Any waker that removed `waiter` holds `inner_mutex` until `post()` returns.
	c.inner_mutex.lock()
	for i := c.waiters.len - 1; i >= 0; i-- {
		// Compare by address so pointer equality does not fall back to struct value equality.
		if voidptr(c.waiters[i]) == voidptr(waiter) {
			c.waiters.delete(i)
			break
		}
	}
	c.inner_mutex.unlock()
	waiter.destroy()
	unsafe { free(waiter) }

	// Re-acquire external lock before returning
	c.mutex.lock()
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
		waiter.post() // Wake up the thread
	}
}

// broadcast wakes all waiting threads.
@[direct_array_access]
pub fn (mut c Cond) broadcast() {
	c.inner_mutex.lock()
	defer { c.inner_mutex.unlock() }
	// Release all waiting semaphores
	for i in 0 .. c.waiters.len {
		mut waiter := c.waiters[i]
		waiter.post() // Wake up the thread
	}
	c.waiters.clear()
}
