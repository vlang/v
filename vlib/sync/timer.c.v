module sync

import time

// Timer sends the current time on `c` after its duration elapses.
pub struct Timer {
	stop chan bool
	done chan bool
pub:
	c chan time.Time
}

struct TimerThreadArgs {
mut:
	duration       time.Duration
	output         chan time.Time
	stop           chan bool
	done           chan bool
	prealloc_scope voidptr
}

fn new_timer_thread_args(duration time.Duration, output chan time.Time, stop chan bool, done chan bool) &TimerThreadArgs {
	// Keep the channels visible to tracing collectors until the detached worker finishes.
	mut args := unsafe { &TimerThreadArgs(vcalloc(int(sizeof(TimerThreadArgs)))) }
	if args == nil {
		panic('could not allocate timer thread arguments')
	}
	args.duration = duration
	args.output = output
	args.stop = stop
	args.done = done
	$if prealloc {
		args.prealloc_scope = unsafe { prealloc_scope_retain_current() }
	}
	return args
}

fn free_timer_thread_args(args &TimerThreadArgs) {
	$if prealloc {
		scope := args.prealloc_scope
		unsafe {
			prealloc_scope_release(scope)
		}
	}
	unsafe {
		free(args)
	}
}

// new_timer creates a Timer that sends the current time on its unbuffered channel after `duration`.
pub fn new_timer(duration time.Duration) &Timer {
	timer := new_timer_channels()
	start_timer(duration, timer.c, timer.stop, timer.done)
	return timer
}

fn new_timer_channels() &Timer {
	return &Timer{
		c:    chan time.Time{}
		stop: chan bool{}
		done: chan bool{}
	}
}

fn run_timer(duration time.Duration, output chan time.Time, stop chan bool, done chan bool) {
	defer {
		done.close()
	}
	select {
		_ := <-stop {
			return
		}
		duration {
		}
	}
	fired_at := time.now()
	select {
		_ := <-stop {
		}
		output <- fired_at {
		}
	}
}

// stop prevents the Timer from firing and reports whether it stopped an active timer.
pub fn (timer &Timer) stop() bool {
	select {
		timer.stop <- true {
		}
		_ := <-timer.done {
			return false
		}
	}
	return true
}
