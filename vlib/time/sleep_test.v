import os
import time

$if !windows {
	fn C.alarm(seconds u32) u32
}

fn on_alrm(_ os.Signal) {
}

fn test_sleep_nonpositive_duration_returns_promptly() {
	for d in [Duration(-1), Duration(0)] {
		start := time.now()
		time.sleep(d)
		assert time.since(start) < time.second
	}
}

fn test_sleep_retries_after_interrupted_wait() {
	$if !windows {
		os.signal_opt(.alrm, on_alrm) or { return }
		C.alarm(1)
		start := time.now()
		time.sleep(2 * time.second)
		assert time.since(start) >= 2 * time.second
	} $else {
		// Windows has no SIGALRM; the portable test above covers sleep there.
	}
}
