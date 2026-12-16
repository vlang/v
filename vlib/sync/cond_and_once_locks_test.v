import sync
import sync.stdatomic { new_atomic }

// Test single thread wake-up scenario for condition variable
fn test_single_thread_wakeup() {
	mut mutex := sync.new_mutex()
	mut cond := sync.new_cond(mutex)
	mut done := new_atomic(false)
	mut wake_count := new_atomic(0)
	ready_ch := chan bool{cap: 1}
	done_ch := chan bool{cap: 1}
	defer {
		ready_ch.close()
		done_ch.close()
	}

	// Spawn waiting thread
	spawn fn [mut done, mut wake_count, mut cond, mut mutex, ready_ch, done_ch] () {
		mutex.lock()
		defer {
			mutex.unlock()
		}
		ready_ch <- true // Notify main thread of readiness

		// Wait loop for conditional signals
		for !done.load() {
			cond.wait()
			wake_count.add(1)
		}
		done_ch <- true // Notify completion
	}()

	// Wait for the worker to enter waiting state
	_ := <-ready_ch

	// Trigger signaling sequence
	mutex.lock()
	cond.signal() // Wake the waiting thread
	done.store(true) // Terminate worker loop
	cond.signal() // Wake the waiter so it can finish the loop
	mutex.unlock()

	// Verify result
	_ := <-done_ch
	assert wake_count.load() == 1, 'Should wake exactly 1 thread'
}

// Test broadcast wake-up of multiple waiting threads
fn test_broadcast_wakeup() {
	mut mutex := sync.new_mutex()
	mut cond := sync.new_cond(mutex)
	num_threads := 5
	mut wake_counter := new_atomic(0)
	ready_ch := chan bool{cap: num_threads}
	done_ch := chan bool{cap: num_threads}
	defer {
		ready_ch.close()
		done_ch.close()
	}

	// Spawn multiple waiting threads
	for _ in 0 .. num_threads {
		spawn fn [mut wake_counter, mut cond, mut mutex, ready_ch, done_ch] () {
			mutex.lock()
			defer {
				mutex.unlock()
			}
			ready_ch <- true // Notify readiness
			cond.wait() // Wait for broadcast
			wake_counter.add(1)
			done_ch <- true // Notify completion
		}()
	}

	// Wait for all threads to enter waiting state
	for _ in 0 .. num_threads {
		_ := <-ready_ch
	}

	// Trigger broadcast wake-up
	mutex.lock()
	cond.broadcast()
	mutex.unlock()

	// Verify all threads completed
	for _ in 0 .. num_threads {
		_ := <-done_ch
	}
	assert wake_counter.load() == num_threads, 'Should wake all threads'
}

// Test consecutive signal delivery sequencing
fn test_multiple_signals() {
	mut mutex := sync.new_mutex()
	mut cond := sync.new_cond(mutex)
	mut counter := new_atomic(0)
	num_signals := 3
	ready_ch := chan bool{cap: 1}
	wait_sync_ch := chan bool{cap: 1} // Synchronization for wait-sequence tracking
	done_ch := chan bool{cap: 1}
	defer {
		ready_ch.close()
		wait_sync_ch.close()
		done_ch.close()
	}

	spawn fn [num_signals, mut counter, mut cond, mut mutex, ready_ch, wait_sync_ch, done_ch] () {
		mutex.lock()
		defer {
			mutex.unlock()
		}

		ready_ch <- true // Initial readiness notification

		// Process multiple signals sequentially
		for _ in 0 .. num_signals {
			cond.wait()
			counter.add(1)
			wait_sync_ch <- true // Signal processing complete
		}
		done_ch <- true
	}()

	// Wait for initial setup
	_ := <-ready_ch

	// Send first signal
	mutex.lock()
	cond.signal()
	mutex.unlock()

	// Send subsequent signals with synchronization
	for _ in 1 .. num_signals {
		_ := <-wait_sync_ch // Wait for previous signal processing
		mutex.lock()
		cond.signal()
		mutex.unlock()
	}

	_ := <-done_ch
	assert counter.load() == num_signals, 'Signal count should match counter value'
}

// Test lock reacquisition mechanics after wait()
fn test_lock_reacquire() {
	mut mutex := sync.new_mutex()
	mut cond := sync.new_cond(mutex)
	mut lock_held := new_atomic(false)
	ready_ch := chan bool{cap: 1}
	done_ch := chan bool{cap: 1}
	defer {
		ready_ch.close()
		done_ch.close()
	}

	spawn fn [mut lock_held, mut cond, mut mutex, ready_ch, done_ch] () {
		mutex.lock()
		defer {
			mutex.unlock()
		}
		ready_ch <- true

		cond.wait()
		// Test lock state after wakeup
		lock_held.store(!mutex.try_lock()) // Should fail -> store true
		done_ch <- true
	}()

	_ := <-ready_ch

	mutex.lock()
	cond.signal()
	mutex.unlock()

	_ := <-done_ch
	assert lock_held.load(), 'Mutex should be reacquired automatically after wait()'
}

// Test empty signal/broadcast scenario
fn test_signal_without_waiters() {
	mut mutex := sync.new_mutex()
	mut cond := sync.new_cond(mutex)

	// Verify no panic occurs
	mutex.lock()
	cond.signal() // No-op with no waiters
	cond.broadcast() // No-op with no waiters
	mutex.unlock()

	assert true, 'Should handle empty signal operations safely'
}

// Note: this is the same test as `vlib/sync/once_test.v`, but
// it uses an explicit passing of the voidptr parameter in
// once.do_with_param/2, instead of passing a closure of it
// in once.do/1.

struct One {
pub mut:
	i int
}

fn (mut o One) add(i int) {
	o.i = o.i + i
}

fn run(mut once sync.Once, mut o One, c chan bool) {
	once.do_with_param(fn (mut o One) {
		o.add(5)
	}, &o)
	c <- true
}

fn test_once() {
	mut o := &One{}
	mut once := sync.new_once()
	c := chan bool{}
	n := 10

	// It is executed 10 times, but only once actually.
	for i := 0; i < n; i++ {
		spawn run(mut once, mut o, c)
	}
	for i := 0; i < n; i++ {
		<-c
	}
	assert o.i == 5
}

// Ordering test: do_with_param must not return until f() has completed.
// The bug was that count was set to 1 *before* f() ran, so a concurrent
// caller could observe count==1 and return on the fast path while f() was
// still executing (or hadn't started).

struct OrderingState {
pub mut:
	value   u64
	ready   chan bool
	release chan bool
}

fn gated_init(p voidptr) {
	// do_with_param passes the fixture state as an opaque pointer.
	mut s := unsafe { &OrderingState(p) }
	s.ready <- true
	_ := <-s.release
	stdatomic.store_u64(&s.value, 99)
}

fn run_ordering(mut once sync.Once, s &OrderingState) {
	once.do_with_param(gated_init, s)
}

fn test_once_with_param_ordering() {
	s := &OrderingState{
		ready:   chan bool{}
		release: chan bool{}
	}
	mut once := sync.new_once()
	worker := spawn run_ordering(mut once, s)

	_ := <-s.ready
	published := stdatomic.load_u64(&once.count)
	s.release <- true
	once.do_with_param(fn (_ voidptr) {
		assert false, 'the second call must not execute another callback'
	}, s)
	value := stdatomic.load_u64(&s.value)
	worker.wait()
	assert published == 0, 'do_with_param must publish completion after the callback'
	assert value == 99, 'do_with_param must not return before the callback completes'
}

// Concurrent get_or_init must run the initializer exactly once and every
// caller must observe the same value.
fn test_once_lock_get_or_init_runs_once() {
	mut cell := sync.new_once_lock[int]()
	mut calls := new_atomic(0)
	mut bad := new_atomic(0)
	done_ch := chan bool{cap: 8}
	defer {
		done_ch.close()
	}
	for _ in 0 .. 8 {
		spawn fn [mut cell, mut calls, mut bad, done_ch] () {
			for _ in 0 .. 10 {
				v := cell.get_or_init(fn [mut calls] () int {
					calls.add(1)
					return 42
				})
				if v != 42 {
					bad.add(1)
				}
			}
			done_ch <- true
		}()
	}
	for _ in 0 .. 8 {
		_ := <-done_ch
	}
	assert calls.load() == 1, 'initializer must run exactly once'
	assert bad.load() == 0, 'all callers must observe the same value'
	assert cell.get() or { -1 } == 42, 'stored value must be visible afterwards'
}

// set stores the first value and rejects later ones.
fn test_once_lock_set_semantics() {
	mut cell := sync.new_once_lock[int]()
	assert cell.set(1) == true, 'first set must succeed'
	assert cell.set(2) == false, 'second set must fail'
	assert cell.get() or { -1 } == 1, 'first value must be kept'
}

// get before any initialisation is none.
fn test_once_lock_get_none_before_init() {
	mut cell := sync.new_once_lock[string]()
	v := cell.get() or { 'empty' }
	assert v == 'empty', 'get before init must be none'
}

// LazyLock computes once on first access, under concurrency.
fn test_lazy_lock_initializes_once() {
	mut calls := new_atomic(0)
	mut lazy := sync.new_lazy_lock(fn [mut calls] () int {
		calls.add(1)
		return 99
	})
	mut bad := new_atomic(0)
	done_ch := chan bool{cap: 8}
	defer {
		done_ch.close()
	}
	for _ in 0 .. 8 {
		spawn fn [mut lazy, mut bad, done_ch] () {
			if lazy.get() != 99 {
				bad.add(1)
			}
			done_ch <- true
		}()
	}
	for _ in 0 .. 8 {
		_ := <-done_ch
	}
	assert calls.load() == 1, 'lazy initializer must run exactly once'
	assert bad.load() == 0, 'all callers must observe the same value'
}

fn test_once_lock_preserves_set_value_without_running_initializer() {
	mut cell := sync.new_once_lock[int]()
	mut calls := new_atomic(0)
	assert cell.set(7)
	assert cell.get_or_init(fn [mut calls] () int {
		calls.add(1)
		return 42
	}) == 7
	assert calls.load() == 0
}
