// vtest ownership
// vtest vflags: -ownership
module main

import sync
import time

fn test_owned_timer_scope() {
	owner := sync.new_owned_timer(time.hour)
	assert !owner.get().c.closed
}

fn test_owned_timer_stop() {
	// Without a receiver, even an elapsed timer can still be stopped.
	for duration in [time.hour, time.nanosecond] {
		owner := sync.new_owned_timer(duration)
		timer := owner.get()
		assert timer.stop()
		assert !timer.stop()
		assert !timer.c.closed
	}
}

fn test_owned_timer_fires() {
	owner := sync.new_owned_timer(time.millisecond)
	timer := owner.get()
	_ = <-timer.c
	assert !timer.stop()
}

fn test_owned_timer_early_drop() {
	mut owner := sync.new_owned_timer(0)
	owner.drop()
	owner.drop()
}
