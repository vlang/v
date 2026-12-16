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
