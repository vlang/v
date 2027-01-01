module synctest

import time

fn test_sleep_advances_virtual_time_without_real_delay() {
	bubble(fn (mut b Bubble) {
		start := b.now()
		assert b.elapsed() == 0
		b.sleep(24 * time.hour)
		assert b.elapsed() == 24 * time.hour
		assert b.now().unix_nano() == start.unix_nano() + i64(24 * time.hour)
		b.sleep(750 * time.millisecond)
		assert b.elapsed() == 24 * time.hour + 750 * time.millisecond
		b.sleep(0)
		b.sleep(-time.second)
		assert b.elapsed() == 24 * time.hour + 750 * time.millisecond
	})
}

fn test_wait_fires_next_timer_only() {
	bubble(fn (mut b Bubble) {
		t1 := b.new_timer(3 * time.second)
		t2 := b.new_timer(5 * time.second)
		b.wait()
		assert b.elapsed() == 3 * time.second
		first := <-t1.c
		assert first.unix_nano() == b.now().unix_nano()
		select {
			_ := <-t2.c {
				assert false, 'later timer fired early'
			}
			else {
			}
		}
		b.wait()
		assert b.elapsed() == 5 * time.second
		second := <-t2.c
		assert second.unix_nano() == b.now().unix_nano()
		assert !b.advance()
	})
}

fn test_wait_quiescence_with_spawned_work() {
	bubble(fn (mut b Bubble) {
		done := chan bool{cap: 1}
		b.spawn(fn [done] (mut worker Bubble) {
			worker.sleep(2 * time.minute)
			done <- true
		})
		b.wait()
		assert b.elapsed() == 2 * time.minute
		finished := <-done
		assert finished
	})
}

fn test_block_and_unblock_defer_quiescence() {
	bubble(fn (mut b Bubble) {
		release := chan bool{}
		resumed_tracking := chan bool{}
		resumed := chan bool{cap: 1}
		b.spawn(fn [release, resumed_tracking, resumed] (mut worker Bubble) {
			worker.block()
			_ := <-release
			worker.unblock()
			// Confirm tracking resumed before the caller relies on wait().
			resumed_tracking <- true
			worker.sleep(4 * time.hour)
			resumed <- true
		})
		// The worker is durably blocked, so wait() does not advance time.
		b.wait()
		assert b.elapsed() == 0
		release <- true
		<-resumed_tracking
		b.wait()
		assert b.elapsed() == 4 * time.hour
		done := <-resumed
		assert done
	})
}

fn test_timer_stop_and_reset() {
	bubble(fn (mut b Bubble) {
		mut active := b.new_timer(time.hour)
		assert active.reset(5 * time.minute)
		assert active.stop()
		mut t := b.new_timer(time.second)
		assert t.stop()
		assert !t.stop()
		// reset reports whether the previous timer was still active.
		assert !t.reset(2 * time.second)
		assert b.elapsed() == 0
		b.wait()
		assert b.elapsed() == 2 * time.second
		_ := <-t.c
		assert !t.stop()
		assert !t.reset(time.second)
	})
}

fn test_after_and_convenience_wrappers() {
	bubble(fn (mut b Bubble) {
		ch := b.after(10 * time.minute)
		assert current().id == b.id
		wait()
		assert elapsed() == 10 * time.minute
		fired_at := <-ch
		assert fired_at.unix_nano() == now().unix_nano()
		sleep(time.second)
		assert elapsed() == 10 * time.minute + time.second
	})
}

fn test_nested_and_isolated_bubbles() {
	bubble(fn (mut outer Bubble) {
		outer.sleep(10 * time.second)
		assert outer.elapsed() == 10 * time.second
		bubble(fn [outer] (mut inner Bubble) {
			assert inner.id != outer.id
			assert inner.elapsed() == 0
			inner.sleep(100 * time.hour)
			assert inner.elapsed() == 100 * time.hour
			assert current().id == inner.id
		})
		assert current().id == outer.id
		assert outer.elapsed() == 10 * time.second
		outer.sleep(time.minute)
		assert outer.elapsed() == 10 * time.second + time.minute
	})
}

fn test_explicit_run_and_sequential_bubbles() {
	first := new_bubble()
	first.run(fn (mut b Bubble) {
		b.sleep(time.hour)
		assert b.elapsed() == time.hour
	})
	second := new_bubble()
	second.run(fn [first] (mut b Bubble) {
		assert b.elapsed() == 0
		assert b.id != first.id
		b.sleep(30 * time.second)
		assert b.elapsed() == 30 * time.second
	})
}
