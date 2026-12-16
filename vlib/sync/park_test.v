module sync

import sync.stdatomic { new_atomic }
import time

fn wait_for_registered_park(mut p Parker, tid u64, done chan bool) ! {
	sw := time.new_stopwatch()
	for sw.elapsed() < 2 * time.second {
		p.mutex.lock()
		registered := tid in p.waiters
		p.mutex.unlock()
		select {
			_ := <-done {
				return error('park returned before unpark')
			}
			else {
			}
		}
		if registered {
			return
		}
		time.sleep(time.millisecond)
	}
	return error('park did not register a waiter')
}

fn wait_for_park_return(done chan bool) ! {
	select {
		_ := <-done {
			return
		}
		2 * time.second {
		}
	}
	return error('park did not return after unpark')
}

// A parked worker must stay blocked until unparked, then proceed.
fn test_parker_unpark_wakes_worker() ! {
	mut p := new_parker()
	tid_ch := chan u64{cap: 1}
	done_ch := chan bool{cap: 1}
	worker := spawn fn [mut p, tid_ch, done_ch] () {
		tid_ch <- thread_id()
		p.park()
		done_ch <- true
	}()

	worker_tid := <-tid_ch
	wait_for_registered_park(mut p, worker_tid, done_ch)!
	p.unpark(worker_tid)
	wait_for_park_return(done_ch)!
	worker.wait()
}

// Unpark-before-park must return immediately (stored permit, no lost wakeup).
fn test_parker_unpark_before_park_returns_immediately() {
	mut p := new_parker()
	p.unpark(thread_id())
	// If the permit was lost, this park would hang the test suite.
	p.park()
	assert true, 'park after unpark must return immediately'
}

// Multiple parked workers are each woken by their own unpark.
fn test_parker_unpark_multiple_workers() {
	mut p := new_parker()
	n := 4
	tid_ch := chan u64{cap: n}
	done_ch := chan bool{cap: n}
	mut finished := new_atomic(0)
	defer {
		tid_ch.close()
		done_ch.close()
	}
	for _ in 0 .. n {
		spawn fn [mut p, mut finished, tid_ch, done_ch] () {
			tid_ch <- thread_id()
			p.park()
			finished.add(1)
			done_ch <- true
		}()
	}
	for _ in 0 .. n {
		tid := <-tid_ch
		p.unpark(tid)
	}
	for _ in 0 .. n {
		_ := <-done_ch
	}
	assert finished.load() == n, 'all workers must be woken'
}

fn test_parker_repeated_early_unparks_retain_one_permit() ! {
	mut p := new_parker()
	tid_ch := chan u64{cap: 1}
	start := chan bool{cap: 1}
	done := chan bool{cap: 2}
	worker := spawn fn [mut p, tid_ch, start, done] () {
		tid_ch <- thread_id()
		_ := <-start
		for _ in 0 .. 2 {
			p.park()
			done <- true
		}
	}()
	tid := <-tid_ch
	p.unpark(tid)
	p.unpark(tid)
	start <- true
	wait_for_park_return(done)!
	// The first park consumed the single permit. The second must register.
	wait_for_registered_park(mut p, tid, done)!
	p.unpark(tid)
	wait_for_park_return(done)!
	worker.wait()
}

fn test_parker_reuses_a_worker_id_for_multiple_cycles() {
	mut p := new_parker()
	tid_ch := chan u64{cap: 1}
	done_ch := chan bool{}
	defer { tid_ch.close() }
	defer { done_ch.close() }
	mut worker := spawn fn [mut p, tid_ch, done_ch] () {
		tid_ch <- thread_id()
		for _ in 0 .. 20 {
			p.park()
			done_ch <- true
		}
	}()
	tid := <-tid_ch
	for _ in 0 .. 20 {
		p.unpark(tid)
		// the receive must not be inside the `assert`: `-prod` drops asserts, and the worker
		// would then block for ever in `done_ch <- true`
		got := <-done_ch
		assert got
	}
	worker.wait()
}

// An optimistic stamp validates while nobody writes, and fails after a write.
fn test_stamped_lock_optimistic_validate() {
	mut l := new_stamped_lock()
	stamp := l.try_optimistic_read()
	assert l.validate(stamp) == true, 'uncontended stamp must validate'
	l.write_lock()
	l.write_unlock()
	assert l.validate(stamp) == false, 'stamp must fail after a write'
}

// Two readers may hold the lock at the same time.
fn test_stamped_lock_shared_readers() {
	mut l := new_stamped_lock()
	in_ch := chan bool{cap: 2}
	release_ch := chan bool{cap: 2}
	defer {
		in_ch.close()
		release_ch.close()
	}
	for _ in 0 .. 2 {
		spawn fn [mut l, in_ch, release_ch] () {
			l.read_lock()
			in_ch <- true
			_ := <-release_ch
			l.read_unlock()
		}()
	}
	_ := <-in_ch
	_ := <-in_ch // both readers inside at once proves sharing
	release_ch <- true
	release_ch <- true
	assert true, 'shared readers must both proceed'
}

// A writer waits while a reader holds, then proceeds after release.
fn test_stamped_lock_writer_waits_for_reader() ! {
	mut l := new_stamped_lock()
	mut wrote := new_atomic(false)
	ready := chan bool{cap: 1}
	done_ch := chan bool{cap: 1}
	l.read_lock()
	writer := spawn fn [mut l, mut wrote, ready, done_ch] () {
		ready <- true
		l.write_lock()
		wrote.store(true)
		l.write_unlock()
		done_ch <- true
	}()
	sw := time.new_stopwatch()
	select {
		_ := <-ready {
		}
		2 * time.second {
			l.read_unlock()
			return error('writer did not start')
		}
	}
	mut queued := false
	for !wrote.load() && sw.elapsed() < 2 * time.second {
		l.cond.inner_mutex.lock()
		queued = l.cond.waiters.len > 0
		l.cond.inner_mutex.unlock()
		if queued {
			break
		}
		time.sleep(time.millisecond)
	}
	blocked := !wrote.load()
	l.read_unlock()
	select {
		_ := <-done_ch {
		}
		2 * time.second {
			return error('writer did not proceed after the reader released the lock')
		}
	}
	writer.wait()
	assert queued && blocked, 'writer must wait while a reader holds the lock'
	assert wrote.load() == true, 'writer must proceed after release'
}

// A stamp taken before a write fails even if the write already finished.
fn test_stamped_lock_version_bumps_on_write() {
	mut l := new_stamped_lock()
	first := l.try_optimistic_read()
	l.write_lock()
	l.write_unlock()
	second := l.try_optimistic_read()
	assert first != second, 'version must advance per write'
	assert l.validate(second) == true
}

fn test_stamped_lock_stamp_during_write_stays_invalid() {
	mut l := new_stamped_lock()
	assert !l.validate(0)
	before := l.try_optimistic_read()
	assert before != 0
	l.write_lock()
	during := l.try_optimistic_read()
	assert during == 0
	assert !l.validate(before)
	assert !l.validate(during)
	l.write_unlock()
	assert !l.validate(during)
	assert !l.validate(before)
	assert l.validate(l.try_optimistic_read())
}

// Leave enough headroom for heavily loaded CI runners to schedule both sides of
// the channel handoff before the timer expires.
const timer_test_timeout = 5 * time.second

fn test_timer_fires_once() {
	timer := new_timer(time.millisecond)
	select {
		fired_at := <-timer.c {
			assert fired_at.unix() > 0
		}
		timer_test_timeout {
			assert false, 'timer did not fire'
		}
	}
	assert !timer.stop()
}

fn test_timer_stop_prevents_firing() {
	timer := new_timer(timer_test_timeout)
	assert timer.stop()
	assert !timer.stop()
	// The second stop observes worker completion, so no later send is possible.
	assert timer.done.closed
	select {
		_ := <-timer.c {
			assert false, 'stopped timer fired'
		}
		else {
		}
	}
}

fn wait_select_once(ch &Channel, done chan string, label string) {
	mut channels := [ch]
	directions := [Direction.pop]
	mut value := 0
	mut objs := [voidptr(&value)]
	idx := channel_select(mut channels, directions, mut objs, infinite_timeout)
	match idx {
		0 {
			done <- '${label}:${value}'
		}
		-2 {
			done <- '${label}:closed'
		}
		else {
			done <- '${label}:idx=${idx}'
		}
	}
}

fn pop_subscriber_count(ch &Channel) int {
	ch.read_sub_mtx.lock()
	defer {
		ch.read_sub_mtx.unlock()
	}
	mut count := 0
	mut node := ch.read_subscriber
	for unsafe { node != 0 } {
		count++
		node = node.nxt
	}
	return count
}

fn wait_for_pop_subscribers(ch &Channel, want int) {
	for _ in 0 .. 200 {
		if pop_subscriber_count(ch) == want {
			return
		}
		sync_sleep_nanoseconds(5_000_000)
	}
	assert false, 'timed out waiting for ${want} read select subscriber(s)'
}

fn test_select_waiters_are_fifo() {
	mut ch := new_channel[int](0)
	done := chan string{cap: 2}
	spawn wait_select_once(ch, done, 'first')
	wait_for_pop_subscribers(ch, 1)
	spawn wait_select_once(ch, done, 'second')
	wait_for_pop_subscribers(ch, 2)
	// Let both goroutines settle into sem.wait() inside channel_select.
	// Subscriber registration happens before the first non-blocking try,
	// so there is a small window where the second goroutine is still in
	// its initial try_pop before blocking.
	sync_sleep_nanoseconds(50_000_000)
	value := 999
	ch.push(&value)
	assert <-done == 'first:999'
	ch.close()
	assert <-done == 'second:closed'
}

const select_handoff_pairs = 64
// Allow for heavily loaded CI runners; a missed handoff still reaches this finite timeout.
const select_handoff_timeout = i64(5_000_000_000)

fn select_send_after_start(ch &Channel, start chan bool, results chan bool, value int) {
	_ := <-start
	mut channels := [ch]
	directions := [Direction.push]
	mut sent := value
	mut objects := [voidptr(&sent)]
	idx := channel_select(mut channels, directions, mut objects, select_handoff_timeout)
	results <- (idx == 0)
}

fn select_receive_after_start(ch &Channel, start chan bool, results chan bool, expected int) {
	_ := <-start
	mut channels := [ch]
	directions := [Direction.pop]
	mut received := 0
	mut objects := [voidptr(&received)]
	idx := channel_select(mut channels, directions, mut objects, select_handoff_timeout)
	results <- (idx == 0 && received == expected)
}

fn test_opposing_unbuffered_selects_do_not_miss_waiting_transition() {
	start := chan bool{cap: select_handoff_pairs * 2}
	results := chan bool{cap: select_handoff_pairs * 2}
	for i in 0 .. select_handoff_pairs {
		ch := new_channel[int](0)
		spawn select_send_after_start(ch, start, results, i + 1)
		spawn select_receive_after_start(ch, start, results, i + 1)
	}
	for _ in 0 .. select_handoff_pairs * 2 {
		start <- true
	}
	for _ in 0 .. select_handoff_pairs * 2 {
		assert <-results
	}
}

struct ChanStruct {
	workers []chan bool
}

fn test_chan_mod_sync() {
	_ := chan bool{cap: 1}
	assert true
}
