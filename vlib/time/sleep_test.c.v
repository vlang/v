import os
import time

$if !windows {
	fn C.alarm(seconds u32) u32
}

fn on_alrm(_ os.Signal) {
}

fn test_sleep_nonpositive_duration_returns_promptly() {
	for d in [time.Duration(-1), time.Duration(0)] {
		start := time.now()
		time.sleep(d)
		assert time.since(start) < time.second
	}
}

fn test_sleep_retries_after_interrupted_wait() ! {
	$if !windows {
		previous := os.signal_opt(.alrm, on_alrm)!
		defer {
			C.alarm(0)
			os.signal_opt(.alrm, previous) or {}
		}
		C.alarm(1)
		start := time.now()
		time.sleep(2 * time.second)
		assert time.since(start) >= 2 * time.second
	} $else {
		// Windows has no SIGALRM; the portable test above covers sleep there.
	}
}
