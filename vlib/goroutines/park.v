// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// Goroutine parking (blocking/unblocking) mechanism.
// Translated from Go's gopark/goready in proc.go.
//
// When a goroutine needs to block (e.g., waiting on a channel),
// it "parks" itself - yielding its M to the scheduler.
// When the condition is met, another goroutine "readies" it
// by putting it back on a run queue.
module goroutines

// gopark puts the current goroutine into a waiting state with no timeout.
// The goroutine can be made runnable again only by calling goready.
// Callers must synchronize wakeups so goready runs only after the context is parked.
// Channel operations provide this synchronization through their internal lock handoff.
// reason describes why the goroutine is parking (for debugging).
// Translated from Go's gopark() in proc.go.
pub fn gopark(reason string) {
	gopark_unlock(reason, unsafe { nil })
}

// gopark_unlock releases lock only after the worker context has been saved.
// Channel waiters remain protected by that lock until the scheduler can ready them.
fn gopark_unlock(reason string, held_lock &SpinLock) {
	mut unlock := unsafe { held_lock }
	mut mp := get_current_m()
	if mp == unsafe { nil } || mp.curg == unsafe { nil } {
		if unlock != unsafe { nil } {
			unlock.release()
		}
		return
	}
	mut gp := mp.curg
	gp.wait_reason = reason
	if is_main_g(gp) {
		gp.status = .waiting
		if unlock != unsafe { nil } {
			unlock.release()
		}
		// The main thread has no scheduler context. The semaphore also retains
		// a wakeup that arrives before wait() starts.
		gsched.main_park.wait()
		gp.status = .running
		gp.wait_reason = ''
		return
	}
	mp.handoff_g = gp
	mp.handoff = .parked
	mp.park_unlock = unlock
	mp.curg = unsafe { nil }
	gp.m = unsafe { nil }
	context_switch(mut &gp.context, &mp.g0.context)
}

// goready puts a waiting goroutine back on a run queue without waiting for it.
// The caller must synchronize with the goroutine's completed park operation.
// Translated from Go's goready() in proc.go.
pub fn goready(gp &Goroutine) {
	if gp == unsafe { nil } {
		return
	}
	if is_main_g(gp) {
		// The semaphore retains a wakeup between unlocking the channel and wait().
		gsched.main_park.post()
		return
	}
	mut g := unsafe { gp }
	if g.status != .waiting {
		return
	}
	g.status = .runnable
	g.wait_reason = ''
	$if is_coroutine ? {
		if g.local {
			local_ready_from_any_thread(g)
			return
		}
	}

	// Put it on the current P's local run queue, or global if no P
	mut pp := unsafe { get_current_p() }
	if pp != unsafe { nil } {
		runq_put(mut pp, g, true)
	} else {
		glob_runq_put(g)
	}

	// Try to wake an idle P to run this goroutine
	wake_p()
}

// gosched yields the processor, allowing other goroutines to run.
// It does not wait for another goroutine to finish.
// Translated from Go's Gosched() / goschedImpl() in proc.go.
pub fn gosched() {
	mut mp := get_current_m()
	if mp == unsafe { nil } {
		return
	}
	mut gp := mp.curg
	if gp == unsafe { nil } {
		return
	}
	if is_main_g(gp) {
		// Goroutines run on worker threads, and the main thread has no scheduler
		// context to yield to.
		return
	}
	pp := mp.p
	if pp == unsafe { nil } {
		return
	}

	// Publish the runnable G only after the scheduler has saved this context.
	mp.handoff_g = gp
	mp.handoff = .yielded
	mp.curg = unsafe { nil }
	gp.m = unsafe { nil }
	context_switch(mut &gp.context, &mp.g0.context)
}

// is_main_g reports whether gp is the main goroutine. It compares pointers, since
// `==` on two references compares the pointed-to structs when the pointers differ.
@[inline]
fn is_main_g(gp &Goroutine) bool {
	return voidptr(gp) == voidptr(gsched.main_g)
}

// Sudog represents a G in a wait list (e.g., channel wait queue).
// Translated from Go's sudog struct in runtime2.go.
pub struct Sudog {
pub mut:
	g       &Goroutine = unsafe { nil } // the waiting goroutine
	next    &Sudog     = unsafe { nil } // next in wait list
	prev    &Sudog     = unsafe { nil } // prev in wait list
	elem    voidptr // data element (may point to stack)
	success bool    // true if woken by successful channel op
	c       voidptr // channel pointer
}

// WaitQ is a wait queue of Sudogs (used by channels).
// Translated from Go's waitq struct in runtime2.go.
pub struct WaitQ {
pub mut:
	first &Sudog = unsafe { nil }
	last  &Sudog = unsafe { nil }
}

// enqueue appends s to the wait queue without blocking.
pub fn (mut q WaitQ) enqueue(s &Sudog) {
	mut sg := unsafe { s }
	sg.next = unsafe { nil }
	sg.prev = q.last
	if q.last != unsafe { nil } {
		q.last.next = sg
	} else {
		q.first = sg
	}
	q.last = sg
}

// dequeue removes and returns the first waiting sudog, or nil if empty.
@[unsafe]
pub fn (mut q WaitQ) dequeue() &Sudog {
	sg := q.first
	if sg == unsafe { nil } {
		return unsafe { nil }
	}
	q.first = sg.next
	if q.first != unsafe { nil } {
		q.first.prev = unsafe { nil }
	} else {
		q.last = unsafe { nil }
	}
	mut s := unsafe { sg }
	s.next = unsafe { nil }
	s.prev = unsafe { nil }
	return s
}

// empty reports whether the wait queue has no waiting sudogs.
pub fn (q &WaitQ) empty() bool {
	return q.first == unsafe { nil }
}
