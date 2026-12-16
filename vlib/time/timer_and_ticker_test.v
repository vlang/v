module time

fn test_timer_fires() {
	mut timer := new_timer(millisecond)
	defer { timer.stop() }
	select {
		fired_at := <-timer.c {
			assert fired_at.unix() > 0
		}
		5 * second {
			assert false, 'timer did not fire'
		}
	}
	assert !timer.stop()
	assert !timer.c.closed
}

fn test_timer_stop() {
	mut timer := new_timer(hour)
	assert timer.stop()
	assert timer.done_ch.closed
	assert !timer.c.closed
}

const timer_lifecycle_timeout = 5 * second

fn wait_for_timer_worker(done chan bool) {
	select {
		_ := <-done {
		}
		timer_lifecycle_timeout {
			assert false, 'timer worker did not finish'
		}
	}
}

fn test_timer_stop_active_reports_success() {
	mut failures := 0
	for _ in 0 .. 32 {
		mut timer := new_timer(hour)
		if !timer.stop() {
			failures++
		}
		wait_for_timer_worker(timer.done_ch)
		assert !timer.stop()
	}
	assert failures == 0, '${failures} active timers reported that stop failed'
}

fn test_timer_reset_stopped_reports_inactive() {
	mut timer := new_timer(hour)
	timer.stop()
	wait_for_timer_worker(timer.done_ch)
	was_active := timer.reset(hour)
	timer.stop()
	assert !was_active
}

fn test_timer_reset_expired_reports_inactive() {
	mut timer := new_timer(0)
	select {
		_ := <-timer.c {
		}
		timer_lifecycle_timeout {
			assert false, 'timer did not fire'
		}
	}
	wait_for_timer_worker(timer.done_ch)
	was_active := timer.reset(hour)
	timer.stop()
	assert !was_active
}

fn test_timer_reset_discards_old_event() {
	mut timer := new_timer(0)
	wait_for_timer_worker(timer.done_ch)
	timer.reset(hour)
	mut stale := false
	select {
		_ := <-timer.c {
			stale = true
		}
		else {
		}
	}
	timer.stop()
	assert !stale, 'reset left the previous expiration in the channel'
}

fn test_timer_stop_discards_old_event() {
	mut timer := new_timer(0)
	wait_for_timer_worker(timer.done_ch)
	timer.stop()
	select {
		_ := <-timer.c {
			assert false, 'stop left the previous expiration in the channel'
		}
		else {
		}
	}
}

fn test_timer_reset_releases_previous_worker() {
	mut timer := new_timer(hour)
	previous_done := timer.done_ch
	assert timer.reset(0)
	wait_for_timer_worker(previous_done)
	select {
		_ := <-timer.c {
		}
		timer_lifecycle_timeout {
			assert false, 'reset timer did not fire'
		}
	}
	assert !timer.stop()
}

fn test_timer_repeated_stop_and_reset() {
	mut timer := new_timer(hour)
	assert timer.stop()
	for _ in 0 .. 32 {
		assert !timer.reset(hour)
		assert timer.stop()
		assert timer.done_ch.closed
		assert !timer.stop()
	}
}

fn stop_timer_for_test(mut timer Timer, results chan bool) {
	results <- timer.stop()
}

fn test_timer_concurrent_stop_reports_one_success() {
	mut timer := new_timer(hour)
	results := chan bool{cap: 8}
	for _ in 0 .. 8 {
		spawn stop_timer_for_test(mut timer, results)
	}
	mut successes := 0
	for _ in 0 .. 8 {
		select {
			stopped := <-results {
				if stopped {
					successes++
				}
			}
			timer_lifecycle_timeout {
				assert false, 'concurrent stop blocked'
			}
		}
	}
	assert successes == 1
	assert timer.done_ch.closed
}

fn reset_and_stop_timer_for_test(mut timer Timer, done chan bool) {
	for _ in 0 .. 16 {
		timer.reset(hour)
		timer.stop()
	}
	done <- true
}

fn test_timer_concurrent_reset_and_stop() {
	mut timer := new_timer(hour)
	done := chan bool{cap: 4}
	for _ in 0 .. 4 {
		spawn reset_and_stop_timer_for_test(mut timer, done)
	}
	for _ in 0 .. 4 {
		select {
			_ := <-done {
			}
			timer_lifecycle_timeout {
				assert false, 'concurrent reset and stop blocked'
			}
		}
	}
	timer.stop()
	assert timer.done_ch.closed
	assert timer.c.len == 0
}

fn test_timer_nonpositive_durations_fire() {
	for d in [Duration(0), -millisecond, Duration(i64(-9223372036854775807) - 1)] {
		mut timer := new_timer(d)
		select {
			_ := <-timer.c {
			}
			timer_lifecycle_timeout {
				assert false, 'nonpositive timer did not fire'
			}
		}
		assert !timer.stop()
	}
}

fn test_timer_does_not_fire_before_its_duration() {
	duration := 20 * millisecond
	started := sys_mono_now()
	mut timer := new_timer(duration)
	defer { timer.stop() }
	select {
		_ := <-timer.c {
			assert sys_mono_now() - started >= u64(duration)
		}
		timer_lifecycle_timeout {
			assert false, 'timer did not fire'
		}
	}
}

fn test_ticker_fires() {
	mut ticker := new_ticker(millisecond)
	defer { ticker.stop() }
	for _ in 0 .. 3 {
		select {
			tick := <-ticker.c {
				assert tick.unix() > 0
			}
			5 * second {
				assert false, 'ticker did not fire'
			}
		}
	}
}

fn test_ticker_stop() {
	mut ticker := new_ticker(hour)
	ticker.stop()
	assert ticker.done_ch.closed
	assert !ticker.c.closed
}

const ticker_lifecycle_timeout = 5 * second

fn stop_ticker_twice_for_test(mut ticker Ticker, done chan bool) {
	ticker.stop()
	ticker.stop()
	done <- true
}

fn test_ticker_repeated_stop_does_not_block() {
	mut ticker := new_ticker(hour)
	done := chan bool{cap: 1}
	spawn stop_ticker_twice_for_test(mut ticker, done)
	select {
		_ := <-done {
		}
		ticker_lifecycle_timeout {
			assert false, 'repeated stop blocked until the ticker interval elapsed'
		}
	}
}

fn test_ticker_stop_ends_sleeping_worker() {
	mut ticker := new_ticker(hour)
	ticker.stop()
	assert ticker.done_ch.closed, 'stop returned while its worker was still sleeping'
}

fn test_ticker_stop_with_full_channel() {
	mut ticker := new_ticker(millisecond)
	deadline := sys_mono_now() + u64(ticker_lifecycle_timeout)
	for ticker.c.len == 0 && sys_mono_now() < deadline {
		sleep(millisecond)
	}
	assert ticker.c.len == 1, 'ticker did not produce its first tick'
	ticker.stop()
	select {
		_ := <-ticker.c {
			assert false, 'stop left a stale tick in the channel'
		}
		else {
		}
	}
}

fn stop_ticker_for_test(mut ticker Ticker, done chan bool) {
	ticker.stop()
	done <- true
}

fn test_ticker_concurrent_stop() {
	mut ticker := new_ticker(hour)
	done := chan bool{cap: 8}
	for _ in 0 .. 8 {
		spawn stop_ticker_for_test(mut ticker, done)
	}
	for _ in 0 .. 8 {
		select {
			_ := <-done {
			}
			ticker_lifecycle_timeout {
				assert false, 'concurrent stop blocked'
			}
		}
	}
	assert ticker.done_ch.closed
	assert ticker.c.len == 0
	assert !ticker.c.closed
}

fn test_ticker_stop_after_receiving() {
	mut ticker := new_ticker(millisecond)
	select {
		_ := <-ticker.c {
		}
		ticker_lifecycle_timeout {
			assert false, 'ticker did not fire'
		}
	}
	ticker.stop()
	assert ticker.done_ch.closed
	assert ticker.c.len == 0
	select {
		_ := <-ticker.c {
			assert false, 'stopped ticker sent another tick'
		}
		else {
		}
	}
}

fn test_ticker_does_not_fire_before_first_interval() {
	duration := 20 * millisecond
	started := sys_mono_now()
	mut ticker := new_ticker(duration)
	defer { ticker.stop() }
	select {
		_ := <-ticker.c {
			assert sys_mono_now() - started >= u64(duration)
		}
		ticker_lifecycle_timeout {
			assert false, 'ticker did not fire'
		}
	}
}

fn test_ticker_largest_interval_is_interruptible() {
	mut ticker := new_ticker(Duration(9223372036854775807))
	done := chan bool{cap: 1}
	spawn stop_ticker_for_test(mut ticker, done)
	select {
		_ := <-done {
		}
		ticker_lifecycle_timeout {
			assert false, 'maximum-interval ticker could not be stopped'
		}
	}
	assert ticker.done_ch.closed
}

const one_second_ns = i64(second)

fn test_sys_mono_now_never_goes_backwards() {
	mut previous := sys_mono_now()
	for _ in 0 .. 1000 {
		current := sys_mono_now()
		assert current >= previous, 'went from ${previous} back to ${current}'
		previous = current
	}
}

fn test_sys_mono_now_advances_over_a_known_nap() {
	nap := 50 * millisecond
	before := sys_mono_now()
	sleep(nap)
	elapsed := i64(sys_mono_now() - before)
	// Windows sleep granularity and scheduler jitter both inflate the wait, so
	// only the lower bound is tight.
	assert elapsed >= i64(nap) / 2, 'a 50 ms nap measured ${elapsed} ns'
}

fn test_sys_mono_now_counts_nanoseconds() {
	nap := 100 * millisecond
	before_wall := now().unix_nano()
	before_mono := sys_mono_now()
	after_start_wall := now().unix_nano()
	sleep(nap)
	before_end_wall := now().unix_nano()
	elapsed_mono := i64(sys_mono_now() - before_mono)
	after_wall := now().unix_nano()
	assert elapsed_mono >= i64(nap) / 2, 'a 100 ms nap measured ${elapsed_mono} ns'
	// Bracket both monotonic reads with wall-clock reads so scheduling pauses
	// between clock calls remain inside the measured bounds.
	assert elapsed_mono >= before_end_wall - after_start_wall - one_second_ns
	assert elapsed_mono <= after_wall - before_wall + one_second_ns
}

fn test_sys_mono_now_measures_short_spans() {
	before := sys_mono_now()
	mut sum := u64(0)
	for i in 0 .. 1000 {
		sum += u64(i)
	}
	elapsed := i64(sys_mono_now() - before)
	assert sum == 499500
	assert elapsed >= 0
}

fn test_sys_mono_now_survives_a_long_running_loop() {
	before := sys_mono_now()
	mut acc := u64(0)
	for i in 0 .. 200 {
		for j in 0 .. 5000 {
			acc += u64(i * 5000 + j)
		}
	}
	elapsed := i64(sys_mono_now() - before)
	assert acc == 499999500000
	assert elapsed >= 0
}

fn test_stopwatch_elapsed_uses_explicit_started_state() {
	sw := StopWatch{
		started: true
		start:   0
		end:     7
	}
	assert sw.elapsed() == 7
}
