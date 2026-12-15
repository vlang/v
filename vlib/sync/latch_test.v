import sync
import time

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
