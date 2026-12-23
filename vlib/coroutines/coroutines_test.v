module coroutines

import time

struct SleepResult {
mut:
	slept bool
}

// sleep_on_thread runs the plain OS-thread sleep path on a worker thread.
fn sleep_on_thread(arg voidptr) {
	mut r := unsafe { &SleepResult(arg) }
	sleep(0)
	r.slept = true
}

fn test_sleep_returns_for_zero_and_positive_durations() {
	sleep(time.Duration(0))
	sleep(1 * time.millisecond)
}

fn test_sleep_returns_on_a_worker_thread() {
	mut r := SleepResult{}
	h := spawn sleep_on_thread(voidptr(&r))
	h.wait()
	assert r.slept
}
