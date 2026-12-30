import os.notify
import time

fn test_wait_with_timeout_longer_than_one_second() {
	mut notifier := notify.new()!
	defer {
		notifier.close() or {}
	}

	stopwatch := time.new_stopwatch()
	events := notifier.wait(1250 * time.millisecond)
	elapsed := stopwatch.elapsed()
	assert events.len == 0
	assert elapsed >= 1200 * time.millisecond
}
