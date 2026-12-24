// vtest build: windows
// Copyright (c) 2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// Scheduler pool, worker reuse, join and park coverage for the goroutines module.
module goroutines

import time

// Fiber stacks are not scanned by Boehm yet; match the existing goroutines suite.
fn testsuite_begin() {
	gc_disable()
}

fn testsuite_end() {
	gc_enable()
}

// recv_int_within receives one int from c, polling until timeout_ms elapses.
// Polling with a deadline keeps a scheduler regression a failing test instead of a hang.
fn recv_int_within(c &Chan, timeout_ms int) int {
	deadline := time.now().unix_milli() + timeout_ms
	for {
		mut value := -1
		received, ok := chan_recv(c, voidptr(&value), false)
		if received {
			assert ok
			return value
		}
		if time.now().unix_milli() >= deadline {
			assert false, 'timed out waiting for a channel value'
			return -1
		}
		time.sleep(time.millisecond)
	}
}

// wait_count_at_most waits until num_goroutine() drops to limit or below.
fn wait_count_at_most(limit int, timeout_ms int) bool {
	deadline := time.now().unix_milli() + timeout_ms
	for time.now().unix_milli() < deadline {
		if num_goroutine() <= limit {
			return true
		}
		time.sleep(time.millisecond)
	}
	return num_goroutine() <= limit
}

// test_acquire_p_takes_a_processor_from_the_idle_pool checks the idle-P pool
// round trip. It runs before any goroutine in this file, so no worker M can
// race for the processor that is parked here.
fn test_acquire_p_takes_a_processor_from_the_idle_pool() {
	parked := &Processor{
		id: 4242
	}
	gsched.mu.acquire()
	pid_put(parked)
	before := gsched.npidle
	gsched.mu.release()
	mut mp := &Machine{}
	acquire_p(mut mp)
	assert mp.p == parked
	assert parked.m == mp
	assert parked.status == .running
	gsched.mu.acquire()
	assert gsched.npidle == before - 1
	gsched.mu.release()
}

struct CountGate {
	ready &Chan
	gate  &Chan
}

fn count_gate_worker(arg voidptr) {
	st := unsafe { &CountGate(arg) }
	mut one := 1
	chan_send(st.ready, voidptr(&one), true)
	mut value := 0
	chan_recv(st.gate, voidptr(&value), true)
}

// test_num_goroutine_counts_only_live_goroutines runs before this file starts
// any goroutine, so the baseline is the empty registry.
fn test_num_goroutine_counts_only_live_goroutines() {
	baseline := num_goroutine()
	st := &CountGate{
		ready: chan_make(int(sizeof(int)), 1)
		gate:  chan_make(int(sizeof(int)), 1)
	}
	goroutine_create(voidptr(count_gate_worker), voidptr(st), 0)
	assert recv_int_within(st.ready, 30000) == 1
	// The worker is blocked on the gate, so it is alive and must be counted.
	assert num_goroutine() == baseline + 1
	mut one := 1
	chan_send(st.gate, voidptr(&one), true)
	assert wait_count_at_most(baseline, 30000), 'exited worker is still counted as live'
}

fn test_set_max_procs_updates_and_restores_the_count() {
	old := set_max_procs(1)
	defer {
		set_max_procs(old)
	}
	assert old >= 1
	assert gomaxprocs == 1
	// Repeating the current value and passing invalid values are no-ops.
	assert set_max_procs(1) == 1
	assert set_max_procs(0) == 1
	assert set_max_procs(-4) == 1
	assert gomaxprocs == 1
}

fn test_p_free_list_reuses_dead_goroutines() {
	mut pp := Processor{}
	reused := &Goroutine{
		id: 77
	}
	pp.g_free.push(reused)
	assert gfget(mut pp) == reused
	assert pp.g_free.empty()
	assert gfget(mut pp) == unsafe { nil }
}

struct NestedCreate {
	out  &Chan
	done &Chan
}

fn nested_child_worker(arg voidptr) {
	st := unsafe { &NestedCreate(arg) }
	mut value := 11
	chan_send(st.out, voidptr(&value), true)
}

fn nested_parent_worker(arg voidptr) {
	st := unsafe { &NestedCreate(arg) }
	// This runs on a worker M with a P, so newproc1 takes the P-local free
	// list path (gfget) instead of the main thread's global path.
	for _ in 0 .. 4 {
		goroutine_create(voidptr(nested_child_worker), voidptr(st), 0)
		mut value := 0
		chan_recv(st.out, voidptr(&value), true)
		assert value == 11
	}
	mut one := 1
	chan_send(st.done, voidptr(&one), true)
}

fn test_worker_created_goroutines_run_and_join() {
	st := &NestedCreate{
		out:  chan_make(int(sizeof(int)), 0)
		done: chan_make(int(sizeof(int)), 1)
	}
	goroutine_create(voidptr(nested_parent_worker), voidptr(st), 0)
	assert recv_int_within(st.done, 30000) == 1
}

fn gopark_waker(_ voidptr) {
	// goready on the main goroutine posts main_park, and the semaphore keeps
	// that wakeup even if it arrives before gopark starts waiting.
	goready(gsched.main_g)
}

fn test_gopark_main_goroutine_waits_for_goready() {
	goroutine_create(voidptr(gopark_waker), unsafe { nil }, 0)
	gopark('test park')
	gp := unsafe { get_current_g() }
	assert is_main_g(gp)
	assert gp.status == .running
	assert gp.wait_reason == ''
}

struct JoinTask {
	done &Chan
	id   int
}

fn join_task_worker(arg voidptr) {
	task := unsafe { &JoinTask(arg) }
	mut id := task.id
	chan_send(task.done, voidptr(&id), true)
}

// test_join_many_workers is a wait-group style join: every worker reports once
// and main finishes only after all of them reported.
fn test_join_many_workers() {
	count := 32
	done := chan_make(int(sizeof(int)), count)
	mut tasks := []&JoinTask{cap: count}
	for i in 0 .. count {
		task := &JoinTask{
			done: done
			id:   i
		}
		tasks << task
		goroutine_create(voidptr(join_task_worker), voidptr(task), 0)
	}
	mut seen := []bool{len: count}
	for _ in 0 .. count {
		id := recv_int_within(done, 30000)
		assert id >= 0 && id < count
		assert !seen[id]
		seen[id] = true
	}
	for i in 0 .. count {
		assert seen[i]
	}
}

fn test_gqueue_push_front() {
	mut q := GoroutineQueue{}
	mut first := &Goroutine{
		id: 1
	}
	mut second := &Goroutine{
		id: 2
	}
	q.push(first)
	assert q.head == first
	assert q.tail == first
	q.push(second)
	assert q.head == second
	assert q.tail == first
	assert q.size == 2
	gp := unsafe { q.pop() }
	assert gp.id == 2
	gp2 := unsafe { q.pop() }
	assert gp2.id == 1
	assert q.empty()
}

// test_schedule_returns_on_the_main_thread: the main thread owns no processor,
// so the scheduler entry point must return instead of parking.
fn test_schedule_returns_on_the_main_thread() {
	mp := get_current_m()
	assert mp != unsafe { nil }
	assert mp.p == unsafe { nil }
	schedule()
	gp := unsafe { get_current_g() }
	assert is_main_g(gp)
}
