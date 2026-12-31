import sync
import time
import sync.stdatomic { new_atomic }

// All threads must pass the barrier on every round.
fn test_barrier_all_threads_pass_each_round() {
	n := 4
	rounds := 5
	mut b := sync.new_barrier(n)
	mut passed := new_atomic(0)
	done_ch := chan bool{cap: n}
	defer {
		done_ch.close()
	}
	for _ in 0 .. n {
		spawn fn [mut b, mut passed, rounds, done_ch] () {
			for _ in 0 .. rounds {
				_ = b.wait()
				passed.add(1)
			}
			done_ch <- true
		}()
	}
	for _ in 0 .. n {
		_ := <-done_ch
	}
	assert passed.load() == n * rounds, 'all threads must pass the barrier every round'
}

// Exactly one thread is the leader per round.
fn test_barrier_single_leader_per_round() {
	n := 4
	rounds := 5
	mut b := sync.new_barrier(n)
	mut leaders := new_atomic(0)
	done_ch := chan bool{cap: n}
	defer {
		done_ch.close()
	}
	for _ in 0 .. n {
		spawn fn [mut b, mut leaders, rounds, done_ch] () {
			for _ in 0 .. rounds {
				if b.wait() {
					leaders.add(1)
				}
			}
			done_ch <- true
		}()
	}
	for _ in 0 .. n {
		_ := <-done_ch
	}
	assert leaders.load() == rounds, 'exactly one leader per round'
}

// A barrier of one passes immediately and reports leadership.
fn test_barrier_single_thread() {
	mut b := sync.new_barrier(1)
	led := b.wait()
	assert led == true, 'single-thread barrier must pass and lead'
	led_again := b.wait()
	assert led_again == true, 'single-thread barrier must be reusable'
}

// Three parties rendezvous over two phases; the returned phase numbers track.
fn test_phaser_two_phases() {
	mut p := sync.new_phaser()
	p.register()
	p.register()
	p.register()
	mut arrived := new_atomic(0)
	done_ch := chan bool{cap: 2}
	defer {
		done_ch.close()
	}
	for _ in 0 .. 2 {
		spawn fn [mut p, mut arrived, done_ch] () {
			assert p.arrive_and_wait() == 0, 'first rendezvous completes phase 0'
			arrived.add(1)
			assert p.arrive_and_wait() == 1, 'second rendezvous completes phase 1'
			arrived.add(1)
			done_ch <- true
		}()
	}
	assert p.arrive_and_wait() == 0
	arrived.add(1)
	assert p.arrive_and_wait() == 1
	arrived.add(1)
	for _ in 0 .. 2 {
		_ := <-done_ch
	}
	assert arrived.load() == 6, 'all three parties must pass both phases'
	assert p.phase_number() == 2
}

// A deregistering arrival can complete the phase for the waiter left behind.
fn test_phaser_deregister_shrinks_parties() {
	mut p := sync.new_phaser()
	p.register()
	p.register()
	done_ch := chan bool{cap: 1}
	defer {
		done_ch.close()
	}
	spawn fn [mut p, done_ch] () {
		assert p.arrive_and_deregister() == 0
		done_ch <- true
	}()
	assert p.arrive_and_wait() == 0, 'deregistering arrival must release the waiter'
	_ := <-done_ch
	assert p.phase_number() == 1
	// one party left: arrives pass straight through
	assert p.arrive_and_wait() == 1
	assert p.phase_number() == 2
}

// Zero parties: arrival is a no-op returning the current phase.
fn test_phaser_empty_passes_through() {
	mut p := sync.new_phaser()
	assert p.arrive_and_wait() == 0
	assert p.phase_number() == 0
}

// Waiters are released exactly when the counter reaches zero.
fn test_latch_releases_at_zero() {
	n := 4
	mut l := sync.new_latch(n)
	ready := chan bool{cap: n}
	done_ch := chan int{cap: n}
	defer {
		ready.close()
		done_ch.close()
	}
	for _ in 0 .. n {
		spawn fn [mut l, ready, done_ch] () {
			ready <- true
			l.wait()
			done_ch <- l.count()
		}()
	}
	for _ in 0 .. n {
		_ := <-ready
	}
	for i in 0 .. n - 1 {
		l.count_down()
		assert l.count() == n - 1 - i, 'counter must track countdowns'
	}
	// No waiter may pass while the counter is still positive.
	select {
		_ := <-done_ch {
			assert false, 'latch opened before the final countdown'
		}
		2 * time.millisecond {
		}
	}
	assert l.count() == 1, 'counter must be 1 before the last countdown'
	l.count_down()
	for _ in 0 .. n {
		observed := <-done_ch
		assert observed == 0, 'waiter returned with count ${observed}'
	}
	assert l.count() == 0, 'counter must stay at zero'
}

// A zero latch starts open; spent latches stay open.
fn test_latch_zero_starts_open() {
	mut l := sync.new_latch(0)
	l.wait()
	l.count_down() // no-op past zero
	l.wait()
	assert l.count() == 0, 'counter must stay at zero'
}

// Countdowns past zero are no-ops and never go negative.
fn test_latch_countdown_past_zero_is_noop() {
	mut l := sync.new_latch(1)
	l.count_down()
	l.count_down()
	l.count_down()
	assert l.count() == 0, 'counter must not go negative'
}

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

struct CondPingPongState {
mut:
	ready bool
	done  bool
	steps int
}

fn test_cond_concurrent_wait_ping_pong() {
	mut mutex := sync.new_mutex()
	mut cond := sync.new_cond(mutex)
	mut state := &CondPingPongState{}
	iterations := 200
	done_ch := chan bool{cap: 1}
	defer {
		done_ch.close()
	}

	worker := spawn fn [mut mutex, mut cond, mut state, iterations, done_ch] () {
		for _ in 0 .. iterations {
			mutex.lock()
			for !state.ready {
				cond.wait()
			}
			state.ready = false
			state.steps++
			cond.signal()
			mutex.unlock()
		}
		mutex.lock()
		state.done = true
		cond.broadcast()
		mutex.unlock()
		done_ch <- true
	}()

	for _ in 0 .. iterations {
		mutex.lock()
		state.ready = true
		cond.signal()
		for state.ready && !state.done {
			cond.wait()
		}
		mutex.unlock()
	}
	select {
		_ := <-done_ch {
		}
		5 * time.second {
			assert false, 'concurrent cond.wait ping-pong timed out'
		}
	}
	worker.wait()
	assert state.steps == iterations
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

struct Counter {
pub mut:
	i int
}

fn write_10000(mut co Counter, mut mx sync.Mutex) {
	mx.lock()
	co.i = 10000
	mx.unlock()
}

fn test_mutex() {
	mut co := &Counter{10086}
	mut mx := sync.new_mutex()
	mx.lock()
	co.i = 888
	th := spawn write_10000(mut co, mut mx)
	mx.unlock() // after mx unlock, thread write_10000 can continue
	th.wait()
	mx.destroy()
	assert co.i == 10000
}

fn test_try_lock_mutex() {
	// In Windows, try_lock only avalible after Windows 7
	$if windows {
		$if !windows_7 ? {
			return
		}
	}
	mut mx := sync.new_mutex()
	mx.lock()
	try_fail := mx.try_lock()
	assert try_fail == false
	mx.unlock()
	try_success := mx.try_lock()
	assert try_success == true
	mx.unlock() // you must unlock it, after try_lock success
	mx.destroy()
}

fn test_spinlock() {
	mut counter := 0
	mut s := sync.new_spin_lock()
	defer {
		s.destroy()
	}
	num_threads := 10
	iterations := 10
	mut wg := sync.new_waitgroup()
	wg.add(num_threads)
	attempts := chan bool{cap: num_threads}

	s.lock()
	for _ in 0 .. num_threads {
		spawn fn (mut wg sync.WaitGroup, s &sync.SpinLock, counter_ref &int, iterations int, attempts chan bool) {
			acquired := s.try_lock()
			if acquired {
				s.unlock()
			}
			attempts <- acquired
			for _ in 0 .. iterations {
				s.lock()
				unsafe {
					// The lock protects the shared counter.
					(*counter_ref) = *counter_ref + 1
				}
				s.unlock()
			}
			wg.done()
		}(mut wg, s, &counter, iterations, attempts)
	}
	mut all_blocked := true
	for _ in 0 .. num_threads {
		acquired := <-attempts
		all_blocked = all_blocked && !acquired
	}
	s.unlock()
	wg.wait()
	assert all_blocked
	assert counter == num_threads * iterations

	s.lock()
	acquired_while_locked := s.try_lock()
	s.unlock()
	assert !acquired_while_locked
	acquired := s.try_lock()
	assert acquired
	acquired_again := s.try_lock()
	s.unlock()
	assert !acquired_again
}

fn write_10000_rw(mut co Counter, mut mx sync.RwMutex) {
	mx.lock()
	co.i = 10000
	mx.unlock()
}

fn test_rwmutex() {
	mut co := &Counter{10086}
	mut mx := sync.new_rwmutex()
	mx.lock()
	co.i = 888
	th1 := spawn write_10000_rw(mut co, mut mx)
	mx.unlock() // after mx unlock, thread write_10000_rw can continue
	th1.wait()
	assert co.i == 10000

	mx.rlock()
	th2 := spawn write_10000_rw(mut co, mut mx) // write_10000_rw will be blocked
	co.i = 999 // for demo purpose, don't modify data in rlock!
	time.sleep(1 * time.millisecond)
	assert co.i == 999
	mx.runlock() // after rlock released, write_10000_rw can continue
	th2.wait()
	assert co.i == 10000
	mx.destroy()
}

fn test_try_lock_rwmutex() {
	// In Windows, try_lock only avalible after Windows 7
	$if windows {
		$if !windows_7 ? {
			return
		}
	}
	mut mx := sync.new_rwmutex()

	// try_rlock will always fail when mx locked
	mx.lock()
	try_fail_reading1 := mx.try_rlock()
	try_fail_writing1 := mx.try_wlock()
	assert try_fail_reading1 == false
	assert try_fail_writing1 == false

	mx.unlock()

	// try_rlock will always succeed when mx unlocked,
	// multiple try_rlock can apply to the same mx
	try_success_reading2 := mx.try_rlock()
	try_success_reading3 := mx.try_rlock()
	assert try_success_reading2 == true
	assert try_success_reading3 == true

	// if mx is rlocked, then the try_wlock will fail
	try_fail_writing2 := mx.try_wlock()
	assert try_fail_writing2 == false

	mx.runlock()
	mx.runlock() // you must release rlock multiple times, as it was rlocked multiple times

	// after mx release all rlock, try_wlock will succeed
	try_success_writing3 := mx.try_wlock()
	assert try_success_writing3 == true

	mx.unlock() // you must unlock it, after try_wlock success
	mx.destroy()
}

struct ZeroRwHolder {
mut:
	rw sync.RwMutex
}

fn test_try_lock_zero_value_rwmutex() {
	$if windows {
		$if !windows_7 ? {
			return
		}
	}
	// try_rlock/try_wlock must work on a zero-value RwMutex like lock/rlock
	// do: all four go through lazy_init(), which also installs the
	// writer-preference kind instead of the libc default.
	// See https://github.com/vlang/v/issues/30146
	mut h := &ZeroRwHolder{}
	assert h.rw.try_wlock() == true
	h.rw.unlock()
	assert h.rw.try_rlock() == true
	h.rw.runlock()
	h.rw.destroy()
}

fn try_zero_rw_read(mut holder ZeroRwHolder, ready chan bool, start chan bool) bool {
	ready <- true
	_ := <-start
	locked := holder.rw.try_rlock()
	if locked {
		holder.rw.runlock()
	}
	return locked
}

fn test_concurrent_try_read_lock_on_zero_value() {
	$if windows {
		return
	}
	for _ in 0 .. 20 {
		mut holder := &ZeroRwHolder{}
		ready := chan bool{cap: 8}
		start := chan bool{cap: 8}
		mut readers := []thread bool{cap: 8}
		for _ in 0 .. 8 {
			readers << spawn try_zero_rw_read(mut holder, ready, start)
		}
		for _ in 0 .. 8 { _ := <-ready }
		for _ in 0 .. 8 { start <- true }
		for reader in readers {
			saw_consistent_value := reader.wait()
			assert saw_consistent_value
		}
		holder.rw.destroy()
	}
}

fn test_shared_modification() {
	shared foo := &[2, 0, 5]
	lock foo {
		unsafe {
			foo[1] = 3
			foo[0] *= 7
			foo[1]--
			foo[2] -= 2
		}
	}
	rlock foo {
		unsafe {
			assert foo[0] == 14
			assert foo[1] == 2
			assert foo[2] == 3
		}
	}
}

@[direct_array_access]
fn test_shared_direct_modification() {
	shared foo := &[2, 0, 5]
	lock foo {
		unsafe {
			foo[1] = 3
			foo[0] *= 7
			foo[1]--
			foo[2] -= 2
		}
	}
	rlock foo {
		unsafe {
			assert foo[0] == 14
			assert foo[1] == 2
			assert foo[2] == 3
		}
	}
}

fn test_concurrent_map_basic() {
	mut m := sync.new_concurrent_map[string, int]()
	m.store('a', 1)
	m.store('b', 2)
	assert m.load('a') or { -1 } == 1
	assert m.load('missing') == none
	v, loaded := m.load_or_store('a', 99)
	assert v == 1 && loaded == true, 'existing value must win'
	v2, loaded2 := m.load_or_store('c', 3)
	assert v2 == 3 && loaded2 == false, 'missing key must store'
	assert m.len() == 3
	m.delete('b')
	m.delete('absent') // no-op
	assert m.len() == 2
	mut got_a := new_atomic(0)
	mut got_c := new_atomic(0)
	mut got_n := new_atomic(0)
	m.range(fn [mut got_a, mut got_c, mut got_n] (k string, v int) bool {
		if k == 'a' {
			got_a.store(v)
		} else if k == 'c' {
			got_c.store(v)
		}
		got_n.add(1)
		return true
	})
	assert got_a.load() == 1
	assert got_c.load() == 3
	assert got_n.load() == 2
}

fn test_concurrent_map_int_keys_and_early_stop() {
	mut m := sync.new_concurrent_map[int, string]()
	for i in 0 .. 100 {
		m.store(i, 'v${i}')
	}
	assert m.len() == 100
	assert m.load(42) or { '' } == 'v42'
	mut visits := new_atomic(0)
	m.range(fn [mut visits] (k int, v string) bool {
		_ = v
		_ = k
		visits.add(1)
		return visits.load() < 5
	})
	assert visits.load() == 5, 'returning false must stop iteration'
}

fn test_concurrent_map_hammer() {
	mut m := sync.new_concurrent_map[int, int]()
	done_ch := chan bool{cap: 8}
	defer {
		done_ch.close()
	}
	for w in 0 .. 8 {
		spawn fn [mut m, w, done_ch] () {
			for i in 0 .. 250 {
				k := w * 250 + i
				m.store(k, k)
				_ := m.load(k) or { -1 }
			}
			done_ch <- true
		}()
	}
	for _ in 0 .. 8 {
		_ := <-done_ch
	}
	assert m.len() == 2000, 'all hammered keys must be present'
	mut total := new_atomic(i64(0))
	m.range(fn [mut total] (k int, v int) bool {
		_ = k
		total.add(i64(v))
		return true
	})
	assert total.load() == i64(2000 * 1999 / 2), 'every value must be visited exactly once in sum'
}

struct ConcurrentMapMutableKey {
mut:
	n int
}

fn test_concurrent_map_pointer_keys_keep_identity_after_mutation() {
	mut key := &ConcurrentMapMutableKey{ n: 1 }
	mut other := &ConcurrentMapMutableKey{ n: 1 }
	m := sync.new_concurrent_map[&ConcurrentMapMutableKey, string]()
	m.store(key, 'first')
	m.store(other, 'second')
	key.n = 2026
	assert m.load(key)? == 'first'
	assert m.load(other)? == 'second'
	value, loaded := m.load_or_store(key, 'wrong')
	assert loaded
	assert value == 'first'
	m.delete(key)
	assert m.load(key) == none
	assert m.len() == 1
}

fn test_concurrent_map_callback_can_mutate_map() {
	m := sync.new_concurrent_map[int, int]()
	m.store(1, 2)
	m.range(fn [m] (key int, value int) bool {
		assert key == 1
		assert value == 2
		m.delete(key)
		return true
	})
	assert m.len() == 0
}
