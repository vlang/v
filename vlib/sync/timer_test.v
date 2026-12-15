module sync

import time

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
