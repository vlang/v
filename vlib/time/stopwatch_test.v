import time

fn test_stopwatch_works_as_intended() {
	mut sw := time.new_stopwatch()
	// sample code that you want to measure:
	println('Hello world')
	time.sleep(1 * time.millisecond)

	println('Greeting the world took: ${sw.elapsed().nanoseconds()}ns')
	assert sw.elapsed().nanoseconds() > 0
}

fn test_stopwatch_time_between_pause_and_start_should_be_skipped_in_elapsed() {
	// Backdate the active intervals and allow for actual scheduling delays.
	interval := 10 * time.millisecond
	mut reference := time.new_stopwatch()
	mut sw := time.new_stopwatch()
	sw.start -= u64(interval)
	first := sw.elapsed()
	assert first >= interval

	sw.pause()
	paused := sw.elapsed()
	assert paused >= first
	assert paused <= interval + reference.elapsed()
	time.sleep(time.millisecond)
	assert sw.elapsed() == paused

	reference.restart()
	sw.start()
	sw.start -= u64(interval)
	resumed := sw.elapsed()
	assert resumed >= paused + interval
	assert resumed <= paused + interval + reference.elapsed()
}
