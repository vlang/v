import os
import os.notify
import time

const negative_timeouts = [time.Duration(-1), -time.millisecond, -1500 * time.millisecond,
	-time.infinite]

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

struct WaitResult {
	events  []notify.FdEvent
	elapsed time.Duration
}

fn wait_in_thread(shared_notifier notify.FdNotifier, timeout time.Duration, results chan WaitResult, stopwatch time.StopWatch) {
	mut notifier := shared_notifier
	events := notifier.wait(timeout)
	results <- WaitResult{
		events:  events
		elapsed: stopwatch.elapsed()
	}
}

fn check_blocks_until_event(timeout time.Duration) ! {
	mut notifier := notify.new()!
	mut pipe := os.pipe()!
	defer {
		pipe.close()
		notifier.close() or {}
	}
	notifier.add(pipe.read_fd, .read)!

	// Wait in another thread, so that a missed event fails the test instead of hanging it.
	results := chan WaitResult{cap: 1}
	stopwatch := time.new_stopwatch()
	spawn wait_in_thread(notifier, timeout, results, stopwatch)
	time.sleep(200 * time.millisecond)
	pipe.write_string('x')!
	select {
		result := <-results {
			assert result.events.len == 1, 'timeout: ${timeout}'
			assert result.events[0].fd == pipe.read_fd
			assert result.events[0].kind.has(.read)
			assert result.elapsed >= 150 * time.millisecond
		}
		10 * time.second {
			assert false, 'wait(${timeout}) missed the event'
		}
	}
}

fn test_wait_with_infinite_timeout_blocks_until_an_event_arrives() {
	check_blocks_until_event(time.infinite)!
}

fn test_wait_with_timeouts_around_the_kevent_limit_blocks_until_an_event_arrives() {
	check_blocks_until_event(2147483647 * time.second)!
	check_blocks_until_event(2147483648 * time.second)!
}

fn test_wait_with_negative_timeout_returns_pending_events() {
	mut notifier := notify.new()!
	mut pipe := os.pipe()!
	defer {
		pipe.close()
		notifier.close() or {}
	}
	notifier.add(pipe.read_fd, .read)!
	for timeout in negative_timeouts {
		events := notifier.wait(timeout)
		assert events.len == 0, 'timeout: ${timeout}'
	}

	pipe.write_string('x')!
	for timeout in negative_timeouts {
		events := notifier.wait(timeout)
		assert events.len == 1, 'timeout: ${timeout}'
		assert events[0].fd == pipe.read_fd
		assert events[0].kind.has(.read)
	}
}
