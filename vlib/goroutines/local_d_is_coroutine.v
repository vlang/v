module goroutines

import time
import sync

type LocalStart = fn (voidptr) voidptr

struct LocalScheduler {
mut:
	machine  &Machine = unsafe { nil }
	ready    GoroutineQueue
	sleeping &Goroutine = unsafe { nil }
	// A channel may wake a parked coroutine from a different OS thread.
	incoming_mu SpinLock
	incoming    GoroutineQueue
	wake        sync.Semaphore
}

__global local_scheduler = LocalScheduler{}

fn init_local_scheduler() {
	local_scheduler.machine = &Machine{
		local: true
		g0:    &Goroutine{
			status: .running
		}
		p:     &Processor{}
	}
	$if windows {
		// execute() switches from g0 to a goroutine fiber, so the main thread must
		// already be a fiber, and g0 must hold it to switch back on yield or exit.
		local_scheduler.machine.g0.context = convert_thread_to_fiber()
	}
	local_scheduler.wake.init(0)
}

// try_spawn_local queues a detached compiler callback on the main thread's scheduler.
pub fn try_spawn_local(start fn (voidptr) voidptr, arg voidptr) bool {
	if !on_local_scheduler_thread() {
		return false
	}
	mut pp := local_scheduler.machine.p
	mut gp := newproc1(voidptr(start), arg, mut pp)
	gp.local = true
	local_scheduler.ready.push_back(gp)
	return true
}

// in_local_coroutine reports whether the caller is running on a coroutine stack.
pub fn in_local_coroutine() bool {
	mp := get_current_m()
	return mp != unsafe { nil } && mp.local
}

// in_local_scheduler reports whether the caller can yield to the local coroutine
// scheduler: a local coroutine, or the main goroutine that drives it. Callers on
// other OS threads get false and keep their blocking behavior.
pub fn in_local_scheduler() bool {
	return on_local_scheduler_thread()
}

// current_closure_lifetime_slot returns the active lifetime slot on the current
// coroutine, or nil when the caller is running on its OS thread's stack.
@[unsafe]
pub fn current_closure_lifetime_slot() &voidptr {
	mp := get_current_m()
	if mp == unsafe { nil } || !mp.local || mp.curg == unsafe { nil } {
		return unsafe { nil }
	}
	return &mp.curg.closure_lifetime
}

fn on_local_scheduler_thread() bool {
	mp := get_current_m()
	return mp != unsafe { nil } && (mp.local || is_main_g(mp.curg))
}

fn local_ready_from_any_thread(gp &Goroutine) {
	if on_local_scheduler_thread() {
		local_scheduler.ready.push_back(gp)
		return
	}
	local_scheduler.incoming_mu.acquire()
	first := local_scheduler.incoming.empty()
	local_scheduler.incoming.push_back(gp)
	if first {
		local_scheduler.wake.post()
	}
	local_scheduler.incoming_mu.release()
}

fn local_requeue(mut gp Goroutine) {
	if gp.wake_at == 0 {
		local_scheduler.ready.push_back(gp)
		return
	}
	// Insert by deadline. A sleeping G is linked here until it becomes ready.
	mut link := &local_scheduler.sleeping
	unsafe {
		for *link != nil && (*link).wake_at <= gp.wake_at {
			link = &(*link).sched_link
		}
		gp.sched_link = *link
		*link = &gp
	}
}

fn local_collect_ready(now u64) {
	local_scheduler.incoming_mu.acquire()
	if !local_scheduler.incoming.empty() {
		local_scheduler.wake.try_wait()
	}
	for !local_scheduler.incoming.empty() {
		local_scheduler.ready.push_back(unsafe { local_scheduler.incoming.pop() })
	}
	local_scheduler.incoming_mu.release()
	for local_scheduler.sleeping != unsafe { nil } && local_scheduler.sleeping.wake_at <= now {
		mut gp := local_scheduler.sleeping
		local_scheduler.sleeping = gp.sched_link
		gp.wake_at = 0
		local_scheduler.ready.push_back(gp)
	}
}

// sleep_local yields a local coroutine or runs ready coroutines from the main stack.
// It returns false for other OS threads, where the caller should use time.sleep.
pub fn sleep_local(duration time.Duration) bool {
	mp := get_current_m()
	if mp == unsafe { nil } {
		return false
	}
	if mp.local {
		mut gp := mp.curg
		gp.wake_at = if duration > 0 { time.sys_mono_now() + u64(duration) } else { u64(0) }
		gosched()
		return true
	}
	if !is_main_g(mp.curg) {
		return false
	}

	mut machine := local_scheduler.machine
	mut pp := machine.p
	set_current_m(machine)
	defer { set_current_m(mp) }
	mut now := time.sys_mono_now()
	local_collect_ready(now)
	if duration <= 0 {
		// Give current ready tasks one turn. Work they queue runs on a later turn.
		ready_count := local_scheduler.ready.size
		for _ in 0 .. ready_count {
			execute(mut machine, mut pp, unsafe { local_scheduler.ready.pop() })
		}
		return true
	}

	deadline := now + u64(duration)
	for now < deadline {
		if !local_scheduler.ready.empty() {
			execute(mut machine, mut pp, unsafe { local_scheduler.ready.pop() })
		} else {
			sleeping := local_scheduler.sleeping
			wake_at := if sleeping != unsafe { nil } && sleeping.wake_at < deadline {
				sleeping.wake_at
			} else {
				deadline
			}
			local_scheduler.wake.timed_wait(i64(wake_at - now))
		}
		now = time.sys_mono_now()
		local_collect_ready(now)
	}
	return true
}
