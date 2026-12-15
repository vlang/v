module eval

import os
import runtime
import time

fn test_eval_runtime_time_preserves_calendar_and_fractional_timestamps() {
	mut e := create()
	e.run_text('import time
fn main() {
	t := time.unix_nanosecond(1_700_000_000, 123_456_789)
	assert t.year == 2023
	assert t.month == 11
	assert t.day == 14
	assert t.hour == 22
	assert t.minute == 13
	assert t.second == 20
	assert t.nanosecond == 123_456_789
	assert t.unix() == i64(1_700_000_000)
	assert t.unix_milli() == i64(1_700_000_000_123)
	assert t.unix_micro() == i64(1_700_000_000_123_456)
	assert t.unix_nano() == i64(1_700_000_000_123_456_789)
	assert t.is_utc()
	assert t.str() == "2023-11-14 22:13:20"
	assert t.format_ss_milli() == "2023-11-14 22:13:20.123"
	assert t.add(2 * time.second).unix() == i64(1_700_000_002)
	assert t.add_seconds(-2).unix() == i64(1_699_999_998)
	assert t.add_days(1).day == 15
	assert time.unix_nano(1_700_000_000_123_456_789).nanosecond == 123_456_789
	assert time.unix_micro(1_700_000_000_123_456).nanosecond == 123_456_000
	assert time.unix_milli(1_700_000_000_123).nanosecond == 123_000_000
	assert time.unix(0).year == 1970
	assert time.unix(0).unix() == i64(0)
	println("timestamps")
}
') or { panic(err) }
	assert e.stdout() == 'timestamps\n'
}

fn test_eval_runtime_clocks_and_duration_units() {
	mut e := create()
	e.run_text('import time
fn main() {
	before := time.sys_mono_now()
	now := time.now()
	after := time.sys_mono_now()
	assert after >= before
	assert now.year >= 1970
	assert time.utc().is_utc()
	assert time.since(time.unix(0)).seconds() > 0
	assert time.until(time.unix(0)).nanoseconds() < 0
	assert time.second.nanoseconds() == i64(1_000_000_000)
	assert time.second.microseconds() == i64(1_000_000)
	assert time.second.milliseconds() == i64(1_000)
	assert time.second.seconds() == 1.0
	assert time.minute.minutes() == 1.0
	assert time.hour.hours() == 1.0
	assert time.millisecond.str() == "1.000ms"
	assert time.microsecond.str() == "1.000us"
	time.sleep(0)
	println("clocks")
}
') or { panic(err) }
	assert e.stdout() == 'clocks\n'
}

fn test_eval_runtime_used_memory_query() {
	if amount := runtime.used_memory() {
		assert amount > 0
		mut e := create()
		e.run_text('import runtime
fn main() {
	used := runtime.used_memory() or { panic(err) }
	assert used > 0
	assert sizeof(used) == sizeof(u64)
}
') or { panic(err) }
	}
}

fn test_eval_runtime_stopwatch_pause_stop_restart_and_pointer_receivers() {
	mut e := create()
	e.run_text('import time
fn main() {
	mut sw := time.new_stopwatch(auto_start: false)
	assert sw.elapsed().nanoseconds() == i64(0)
	mut pointer := &sw
	pointer.start()
	assert sw.start > 0
	sw.stop()
	stopped := sw.elapsed().nanoseconds()
	assert stopped >= 0
	assert sw.elapsed().nanoseconds() == stopped
	sw.pause()
	assert sw.start == u64(0)
	assert sw.elapsed().nanoseconds() == stopped
	sw.start()
	sw.stop()
	assert sw.elapsed().nanoseconds() >= stopped
	pointer.restart()
	assert sw.start > 0
	assert sw.end == u64(0)
	sw.pause()
	assert sw.elapsed().nanoseconds() >= 0
	println("stopwatch")
}
') or { panic(err) }
	assert e.stdout() == 'stopwatch\n'
}

fn test_eval_runtime_cpu_and_memory_queries_match_host() {
	previous := os.getenv_opt('VJOBS')
	defer {
		if value := previous { os.setenv('VJOBS', value, true) } else { os.unsetenv('VJOBS') }
	}
	os.setenv('VJOBS', '3', true)
	mut e := create()
	e.run_text('import runtime
fn main() {
	assert runtime.nr_jobs() == 3
	println(runtime.nr_cpus())
	println(runtime.is_64bit())
	println(runtime.is_little_endian())
	println(runtime.total_memory() or { uint(0) })
}
') or { panic(err) }
	amount := runtime.total_memory() or { uint(0) }
	assert e.stdout() == '${runtime.nr_cpus()}\n${runtime.is_64bit()}\n${runtime.is_little_endian()}\n${amount}\n'
}

fn test_eval_runtime_time_round_trips_local_and_utc_values() {
	mut e := create()
	for value in [time.now(), time.utc(), time.unix(0), time.unix(-1)] {
		wrapped := e.runtime_time_value(value)
		restored := e.runtime_time_from_value(wrapped) or { panic(err) }
		assert restored.unix() == value.unix()
		assert restored.nanosecond == value.nanosecond
		assert restored.is_local == value.is_local
		assert restored.year == value.year
		assert restored.month == value.month
		assert restored.day == value.day
	}
}

fn test_eval_runtime_clock_queries_are_rejected_at_compile_time() {
	mut e := create()
	e.comptime_mode = true
	e.maybe_call_runtime_time_builtin('time', 'now', []) or {
		assert err.msg() == 'vmeta: host operation `time.now` is not available at compile time'
		return
	}
	assert false
}
