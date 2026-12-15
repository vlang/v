module sync

import time

fn start_phaser_waiter(mut p Phaser) !chan u64 {
	ready := chan bool{cap: 1}
	done := chan u64{cap: 1}
	spawn fn [mut p, ready, done] () {
		ready <- true
		done <- p.arrive_and_wait()
	}()
	sw := time.new_stopwatch()
	select {
		_ := <-ready {
		}
		5 * time.second {
			return error('phaser waiter did not start')
		}
	}
	// The worker may still be acquiring the phaser mutex after signalling readiness.
	for {
		p.mutex.lock()
		arrived := p.arrived
		phase := p.phase
		p.mutex.unlock()
		assert phase == 0, 'phase advanced before every remaining party arrived'
		if arrived == 1 {
			return done
		}
		assert sw.elapsed() < 5 * time.second, 'arrival did not reach the barrier'
		time.sleep(time.millisecond)
	}
}

fn test_phaser_deregister_does_not_double_count_arrival() {
	mut p := new_phaser()
	for _ in 0 .. 3 {
		p.register()
	}
	assert p.arrive_and_deregister() == 0
	assert p.phase_number() == 0
	done := start_phaser_waiter(mut p)!
	assert p.arrive_and_wait() == 0
	assert <-done == 0
	assert p.phase_number() == 1
	// Both remaining parties leave the next phase; an empty deregistration is a no-op.
	assert p.arrive_and_deregister() == 1
	assert p.phase_number() == 1
	assert p.arrive_and_deregister() == 1
	assert p.phase_number() == 2
	assert p.arrive_and_deregister() == 2
	assert p.phase_number() == 2
}

fn test_phaser_deregister_releases_already_arrived_party() {
	mut p := new_phaser()
	for _ in 0 .. 3 {
		p.register()
	}
	done := start_phaser_waiter(mut p)!
	assert p.arrive_and_deregister() == 0
	assert p.phase_number() == 0
	assert p.arrive_and_deregister() == 0
	assert <-done == 0
	assert p.phase_number() == 1
}
