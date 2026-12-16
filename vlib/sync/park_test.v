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
