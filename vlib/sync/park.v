module sync

// Parker is a caller-owned registry for parking and unparking threads by
// thread id (see `thread_id`). It is the V-idiomatic equivalent of Rust's
// `std::thread::{park, unpark}`: unlike free functions, it needs no globals,
// so it cannot disturb other code in the module.
//
// A Parker is typically shared between a worker thread, which calls `park`,
// and the thread that later wakes it with `unpark`.
@[heap]
pub struct Parker {
mut:
	mutex   &Mutex
	permits map[u64]bool
	waiters map[u64]&Semaphore
}

// new_parker creates an empty Parker.
pub fn new_parker() &Parker {
	mut m := new_mutex()
	return &Parker{
		mutex: m
	}
}

// park blocks the calling thread until another thread calls `unpark` with its
// thread id. If `unpark` was already called for this thread, park returns
// immediately (stored permit), so wakeups are never lost.
pub fn (mut p Parker) park() {
	tid := thread_id()
	p.mutex.lock()
	if p.take_permit(tid) {
		p.mutex.unlock()
		return
	}
	mut waiter := new_semaphore()
	p.waiters[tid] = waiter
	p.mutex.unlock()
	waiter.wait()
	// The waker may still be inside post. It holds the mutex until post returns.
	p.mutex.lock()
	p.mutex.unlock()
	waiter.destroy()
	// The waker removed this private semaphore before posting.
	unsafe { free(waiter) }
}

// try_park consumes a stored permit for the calling thread without waiting,
// and reports whether one was available. It shares the permit state and mutex
// with `park`.
pub fn (mut p Parker) try_park() bool {
	tid := thread_id()
	p.mutex.lock()
	defer {
		p.mutex.unlock()
	}
	return p.take_permit(tid)
}

// take_permit consumes a permit for `tid` under `p.mutex`.
fn (mut p Parker) take_permit(tid u64) bool {
	if tid in p.permits {
		p.permits.delete(tid)
		return true
	}
	return false
}

// unpark wakes the thread currently parked with the given thread id. If no
// thread is parked with that id yet, a permit is stored so its next `park`
// returns immediately. Repeated unparks without a waiting thread retain one permit.
pub fn (mut p Parker) unpark(tid u64) {
	p.mutex.lock()
	defer {
		p.mutex.unlock()
	}
	if mut waiter := p.waiters[tid] {
		p.waiters.delete(tid)
		waiter.post()
	} else {
		p.permits[tid] = true
	}
}
