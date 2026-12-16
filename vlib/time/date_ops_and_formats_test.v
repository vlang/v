module time

fn test_weekday_known_dates() {
	d := new(Time{
		year:  2026
		month: 10
		day:   14
	}) // a Wednesday
	assert d.weekday() == .wednesday
	e := new(Time{
		year:  2000
		month: 1
		day:   1
	}) // a Saturday
	assert e.weekday() == .saturday
	f := new(Time{
		year:  1970
		month: 1
		day:   1
	}) // a Thursday
	assert f.weekday() == .thursday
	sun := new(Time{
		year:  2024
		month: 12
		day:   1
	})
	assert sun.weekday() == .sunday
}

fn test_add_date_months() {
	t := new(Time{
		year:  2026
		month: 1
		day:   31
	})
	feb := t.add_date(0, 1, 0)
	assert feb.year == 2026 && feb.month == 2 && feb.day == 28, 'Jan 31 + 1M = Feb 28'
	mar := t.add_date(0, 2, 0)
	assert mar.month == 3 && mar.day == 31, 'Jan 31 + 2M = Mar 31'
	year_back := t.add_date(0, -1, 0)
	assert year_back.year == 2025 && year_back.month == 12 && year_back.day == 31
	multi_year := t.add_date(2, 13, 0)
	assert multi_year.year == 2029 && multi_year.month == 2, '2y13m normalizes to Feb'
}

fn test_add_date_days_and_time_preserved() {
	t := new(Time{
		year:       2026
		month:      12
		day:        31
		hour:       13
		minute:     45
		second:     30
		nanosecond: 123_456_789
	})
	next := t.add_date(0, 0, 1)
	assert next.year == 2027 && next.month == 1 && next.day == 1
	assert next.hour == 13 && next.minute == 45 && next.second == 30, 'time of day must be preserved'
	assert next.nanosecond == t.nanosecond
	back := t.add_date(0, 0, -31)
	assert back.year == 2026 && back.month == 11 && back.day == 30
	leap := new(Time{
		year:  2024
		month: 2
		day:   28
	})
	assert leap.add_date(0, 0, 1).day == 29, '2024 is a leap year'
	assert leap.add_date(1, 0, 0).day == 28, '2025 is not'
	assert new(Time{
		year:  2000
		month: 2
		day:   28
	}).add_date(0, 0, 1).day == 29, '2000 is a leap year'
	not_leap := new(Time{
		year:  1900
		month: 2
		day:   28
	})
	rolled := not_leap.add_date(0, 0, 1)
	assert rolled.month == 3 && rolled.day == 1, '1900 is not a leap year: rolls to March'
}

fn test_clock_is_monotonic() {
	first := clock()
	assert first >= 0
	mut spins := 0
	for spins < 5_000_000 {
		spins++
	}
	after := clock()
	assert after >= first, 'clock must never go backwards'
}

fn test_add_date_preserves_location_and_dst_wall_time() {
	loc := load_location('America/New_York')!
	// Noon on the day before the spring transition becomes noon after it.
	before := loc.unix_nanosecond_to_local(1_710_003_600, 123_456_789)!
	after := before.add_date(0, 0, 1)
	assert after.hour == before.hour
	assert after.day == before.day + 1
	assert after.nanosecond == before.nanosecond
	assert after.unix() - before.unix() == 23 * 3600
	result_loc := after.location() or { panic('missing location') }
	assert result_loc.name == loc.name
}

fn test_add_date_ambiguous_and_missing_wall_times() {
	loc := load_location('America/New_York')!
	// 02:30 on March 9 advances past the missing 02:30 on March 10.
	before_gap := loc.unix_to_local(1_709_969_400)!
	gap := before_gap.add_date(0, 0, 1)
	assert gap.month == 3 && gap.day == 10 && gap.hour == 3 && gap.minute == 30
	// Moving backward uses the input's daylight offset, selecting 01:30.
	after_gap := loc.unix_to_local(1_710_138_600)!
	reverse_gap := after_gap.add_date(0, 0, -1)
	assert reverse_gap.month == 3 && reverse_gap.day == 10
	assert reverse_gap.hour == 1 && reverse_gap.minute == 30
	// Keep the original occurrence of the repeated 01:30 when it remains valid.
	daylight := loc.unix_to_local(1_730_611_800)!
	standard := loc.unix_to_local(1_730_615_400)!
	assert daylight.hour == 1 && standard.hour == 1
	assert daylight.add_date(0, 0, 0).unix() == daylight.unix()
	assert standard.add_date(0, 0, 0).unix() == standard.unix()
	previous_day := daylight.add_date(0, 0, -1)
	assert previous_day.add_date(0, 0, 1).unix() == daylight.unix()
	next_day := standard.add_date(0, 0, 1)
	assert next_day.add_date(0, 0, -1).unix() == standard.unix()
}

fn assert_new_checked_fails(t Time, expected string) {
	new_checked(t) or {
		assert err.msg() == expected, 'got `${err.msg()}`, want `${expected}`'
		return
	}
	assert false, 'expected `${t.str()}` to be rejected'
}

fn test_time_new_fills_in_a_default_month_and_day() {
	t := Time.new(Time{ year: 2024 })
	assert t.year == 2024
	assert t.month == 1
	assert t.day == 1
	assert t.hour == 0
	assert t.minute == 0
	assert t.second == 0
	assert t.nanosecond == 0
	assert t.is_local == false
}

fn test_time_new_equals_the_free_function() {
	with_all_fields := Time{
		year:       2024
		month:      3
		day:        10
		hour:       5
		minute:     6
		second:     7
		nanosecond: 891011
	}
	assert new(with_all_fields).str() == Time.new(with_all_fields).str()
	assert new(with_all_fields).unix() == Time.new(with_all_fields).unix()
}

fn test_time_new_computes_unix_from_the_calendar_fields() {
	assert Time.new(Time{ year: 1970, month: 1, day: 1 }).unix() == 0
	assert Time.new(Time{ year: 1970, month: 1, day: 2 }).unix() == 86400
	assert Time.new(Time{ year: 1969, month: 1, day: 1 }).unix() == -31536000
	assert Time.new(Time{ year: 2000, month: 1, day: 1 }).unix() == 946684800
	assert Time.new(Time{ year: 2000, month: 2, day: 29 }).unix() == 951782400
	assert Time.new(Time{ year: 2100, month: 3, day: 1 }).unix() == 4107542400
	assert Time.new(Time{ year: 2024, month: 3, day: 10, hour: 5, minute: 6, second: 7 }).unix() == 1710047167
	assert Time.new(Time{ year: 2024, month: 3, day: 10, hour: 5, minute: 6, second: 7 }).str() == '2024-03-10 05:06:07'
}

// 2000 is a leap year and 2100 is not, so the two spans below are the two
// ends of the rule: January to March is 60 days long in a leap year, 59
// otherwise.
fn test_time_new_handles_the_leap_year_edge_dates() {
	leap := Time.new(Time{ year: 2000, month: 2, day: 29 })
	assert leap.year == 2000
	assert leap.month == 2
	assert leap.day == 29
	assert Time.new(Time{ year: 2000, month: 3, day: 1 }).unix() -
		Time.new(Time{ year: 2000, month: 1, day: 1 }).unix() == 60 * 86400
	assert Time.new(Time{ year: 2100, month: 3, day: 1 }).unix() -
		Time.new(Time{ year: 2100, month: 1, day: 1 }).unix() == 59 * 86400
}

fn test_time_new_accepts_the_extreme_years() {
	assert Time.new(Time{ year: 9999, month: 12, day: 31, hour: 23, minute: 59, second: 59 }).unix() == 253402300799
	assert Time.new(Time{ year: -9999, month: 1, day: 1 }).unix() == -377705116800
	assert Time.new(Time{ year: 1, month: 1, day: 1 }).unix() == -62135596800
	assert Time.new(Time{}).unix() == -62167219200
}

// When `unix` is already set, `Time.new` keeps it rather than recomputing it
// from the calendar fields, which are left untouched even if the two disagree.
fn test_time_new_preserves_an_already_set_unix_value() {
	t := Time{ year: 2024, month: 3, day: 10, unix: 12345 }
	assert Time.new(t).unix() == 12345
	assert Time.new(t).str() == '2024-03-10 00:00:00'
}

// Round-tripping a `Time` through `new` must not move the calendar fields, and
// the unix value must match the one computed from those fields.
fn test_time_new_round_trips_through_unix_dates() {
	for unix_ts in [i64(0), 1, 86400, 1078058096, 1564366499, 1781531121, 4107542400]! {
		built := unix_nanosecond(unix_ts, 0)
		round_tripped := Time.new(built)
		assert round_tripped.str() == built.str(), '${built.str()} -> ${round_tripped.str()}'
		assert round_tripped.unix() == unix_ts, '${unix_ts} -> ${round_tripped.unix()}'
	}
}

// `Time.new` panics on these; `new_checked` reports the same message as an
// error, so it is the cheaper way to pin the validation down.
fn test_new_checked_reports_the_same_validation_as_new() {
	assert_new_checked_fails(Time{ year: 10000 }, 'invalid time: year must be between -9999 and 9999')
	assert_new_checked_fails(Time{ year: -10000 }, 'invalid time: year must be between -9999 and 9999')
	assert_new_checked_fails(Time{ year: 2024, month: 13 }, 'invalid time: month must be between 1 and 12')
	assert_new_checked_fails(Time{ year: 2024, month: 2, day: 30 },
		'invalid time: day must be between 1 and 29 for year 2024, month 2')
	assert_new_checked_fails(Time{ year: 2024, minute: 60 }, 'invalid time: minute must be between 0 and 59')
	assert_new_checked_fails(Time{ year: 2024, second: 60 }, 'invalid time: second must be between 0 and 59')
	assert_new_checked_fails(Time{ year: 2024, second: -1 }, 'invalid time: second must be between 0 and 59')
	assert_new_checked_fails(Time{ year: 2024, nanosecond: 1_000_000_000 },
		'invalid time: nanosecond must be between 0 and 999999999')
	assert_new_checked_fails(Time{ year: 2024, nanosecond: -1 },
		'invalid time: nanosecond must be between 0 and 999999999')
}

fn test_new_checked_agrees_with_new_for_valid_times() {
	for fields in [Time{ year: 2024 }, Time{ year: 2000, month: 2, day: 29 },
		Time{ year: 1, month: 1, day: 1 },
		Time{ year: 9999, month: 12, day: 31, hour: 23, minute: 59, second: 59 }]! {
		assert new_checked(fields) or { Time{} }.str() == Time.new(fields).str()
	}
}

fn test_until_future() {
	target := now().add(hour + 123 * nanosecond)
	before := now()
	duration := until(target)
	after := now()
	assert duration <= target - before
	assert duration >= target - after
}

fn test_until_past() {
	target := now().add(-hour - 123 * nanosecond)
	before := now()
	duration := until(target)
	after := now()
	assert duration <= target - before
	assert duration >= target - after
	assert duration < 0
}

fn test_until_utc() {
	target := utc().add(hour)
	before := now()
	duration := until(target)
	after := now()
	assert duration <= target - before
	assert duration >= target - after
}

fn test_until_current_time() {
	target := now()
	duration := until(target)
	after := now()
	assert duration <= 0
	assert duration >= target - after
}

fn test_unix_microsecond_at_the_epoch() {
	epoch := unix_microsecond(0, 0)
	assert epoch.str() == '1970-01-01 00:00:00'
	assert epoch.unix() == 0
	assert epoch.nanosecond == 0
	assert unix_microsecond(0, 1).nanosecond == 1000
	assert unix_microsecond(0, 1).unix() == 0
}

fn test_unix_microsecond_scales_microseconds_into_nanoseconds() {
	assert unix_microsecond(0, 123456).nanosecond == 123456000
	assert unix_microsecond(0, 999999).nanosecond == 999999000
	assert unix_microsecond(1078058096, 0).nanosecond == 0
	assert unix_microsecond(1078058096, 1).nanosecond == 1000
	assert unix_microsecond(1078058096, 500000).nanosecond == 500000000
	assert unix_microsecond(4107542400, 500000).nanosecond == 500000000
}

fn test_unix_microsecond_keeps_the_epoch_component() {
	assert unix_microsecond(1078058096, 999999).unix() == 1078058096
	assert unix_microsecond(1564366499, 123456).unix() == 1564366499
	assert unix_microsecond(4107542400, 0).unix() == 4107542400
	assert unix_microsecond(1781531121, 42).unix() == 1781531121
}

fn test_unix_microsecond_renders_the_wall_clock() {
	assert unix_microsecond(1078058096, 999999).str() == '2004-02-29 12:34:56'
	assert unix_microsecond(1564366499, 123456).str() == '2019-07-29 02:14:59'
	assert unix_microsecond(4107542400, 500000).str() == '2100-03-01 00:00:00'
	assert unix_microsecond(0, 999999).str() == '1970-01-01 00:00:00'
	assert unix_microsecond(1, 0).str() == '1970-01-01 00:00:01'
}

fn test_unix_microsecond_goes_negative_before_the_epoch() {
	before_epoch := unix_microsecond(-1, 999999)
	assert before_epoch.str() == '1969-12-31 23:59:59'
	assert before_epoch.unix() == -1
	assert before_epoch.nanosecond == 999999000
	two_before := unix_microsecond(-2, 1)
	assert two_before.str() == '1969-12-31 23:59:58'
	assert two_before.unix() == -2
	assert two_before.nanosecond == 1000
}

// `unix_microsecond` splits the epoch and the fraction apart, while
// `unix_micro` takes a single packed microsecond count. They must agree.
fn test_unix_microsecond_agrees_with_unix_micro() {
	for unix_ts in [i64(0), 1, 999999, 1078058096, 1564366499, 1781531121, 4107542400]! {
		for us in [0, 1, 123456, 500000, 999999] {
			split := unix_microsecond(unix_ts, us)
			packed := unix_micro(unix_ts * 1000000 + i64(us))
			assert split.str() == packed.str(), '${unix_ts}.${us}: ${split.str()} != ${packed.str()}'
			assert split.nanosecond == packed.nanosecond, '${unix_ts}.${us}: ${split.nanosecond} != ${packed.nanosecond}'
			assert split.unix() == packed.unix(), '${unix_ts}.${us}: ${split.unix()} != ${packed.unix()}'
		}
	}
}

// A sub-second component must never leak into the epoch, so every microsecond
// value has to land inside the same whole second.
fn test_unix_microsecond_never_crosses_a_second_boundary() {
	for us in [0, 1, 2, 500000, 999998, 999999] {
		assert unix_microsecond(1078058096, us).unix() == 1078058096
	}
	assert unix_microsecond(1078058096 + 1, 0).unix() == 1078058097
}

fn test_days_from_unix_epoch() {
	s := '2000-05-10 22:11:03'
	time_test := parse(s) or {
		eprintln('> failing format: ${s} | err: ${err}')
		assert false
		return
	}
	one_day_in_seconds := 86400

	assert time_test.days_from_unix_epoch() == 11087
	assert time_test.days_from_unix_epoch() == int(time_test.unix / one_day_in_seconds)
	assert days_from_unix_epoch(1970, 1, 1) == 0
	assert days_from_unix_epoch(1970, 2, 1) == 31
	assert days_from_unix_epoch(1970, 3, 1) == 59
	assert days_from_unix_epoch(2022, 11, 10) == 19306
	// years before 1, in the proleptic Gregorian calendar; the year 0 is a leap year
	assert days_from_unix_epoch(1, 1, 1) == -719162
	assert days_from_unix_epoch(0, 12, 31) == -719163
	assert days_from_unix_epoch(0, 3, 1) == -719468
	assert days_from_unix_epoch(0, 2, 29) == -719469
	assert days_from_unix_epoch(0, 1, 1) == -719528
	assert days_from_unix_epoch(-1, 12, 31) == -719529
	assert days_from_unix_epoch(-4, 1, 1) == -720989
	assert days_from_unix_epoch(-400, 3, 1) == -719468 - days_per_400_years
	assert days_from_unix_epoch(-401, 12, 31) == -865626
}

fn test_date_from_days_after_unix_epoch() {
	assert date_from_days_after_unix_epoch(11087).year == 2000
	assert date_from_days_after_unix_epoch(11087).month == 5
	assert date_from_days_after_unix_epoch(11087).day == 10
	assert date_from_days_after_unix_epoch(1).year == 1970
	assert date_from_days_after_unix_epoch(1).month == 1
	assert date_from_days_after_unix_epoch(1).day == 2

	assert date_from_days_after_unix_epoch(31).year == 1970
	assert date_from_days_after_unix_epoch(31).month == 2
	assert date_from_days_after_unix_epoch(31).day == 1

	assert date_from_days_after_unix_epoch(59).year == 1970
	assert date_from_days_after_unix_epoch(59).month == 3
	assert date_from_days_after_unix_epoch(59).day == 1
}

fn assert_greater_time(ms int, t1 Time) {
	sleep(ms * millisecond)
	t2 := now()
	assert t2 > t1
}

// Tests the now in all platform and the gt operator function with at least ms resolution
fn test_now_always_results_in_greater_time() {
	t1 := now()
	$if macos {
		assert_greater_time(1, t1)
		return
	}
	$if windows {
		// Lower resolution of time for windows
		assert_greater_time(15, t1)
		return
	}
	$if linux {
		assert_greater_time(1, t1)
		return
	}
	$if solaris {
		assert_greater_time(1, t1)
		return
	}
	// other platforms may have more accurate resolution,
	// but we do not know that ... so wait at least 1s:
	assert_greater_time(1001, t1)
}

fn test_time1_should_be_same_as_time2() {
	t1 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 100
	})
	t2 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 100
	})
	assert t1 == t2
}

fn test_time1_should_not_be_same_as_time2() {
	t1 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 100
	})
	// Difference is one nanosecond
	t2 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 101
	})
	t3 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 0
	})
	// Difference is one second
	t4 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     4
		nanosecond: 0
	})
	assert t1 != t2
	assert t3 != t4
}

fn test_time1_should_be_greater_than_time2() {
	t1 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 102
	})
	// Difference is one nanosecond
	t2 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 101
	})
	t3 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     5
		nanosecond: 0
	})
	// Difference is one second
	t4 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     4
		nanosecond: 0
	})
	assert t1 > t2
	assert t3 > t4
}

fn test_time2_should_be_less_than_time1() {
	t1 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 102
	})
	// Difference is one nanosecond
	t2 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 101
	})
	t3 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 0
	})
	// Difference is one second
	t4 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     2
		nanosecond: 0
	})
	assert t2 < t1
	assert t4 < t3
}

fn test_time1_should_be_greater_or_equal_to_time2_when_gt() {
	t1 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 102
	})
	// Difference is one nanosecond
	t2 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 101
	})
	t3 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     5
		nanosecond: 0
	})
	// Difference is one second
	t4 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     4
		nanosecond: 0
	})
	assert t1 >= t2
	assert t3 >= t4
}

fn test_time1_should_be_greater_or_equal_to_time2_when_eq() {
	t1 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 100
	})
	// Difference is one nanosecond
	t2 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 100
	})
	t3 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 0
	})
	// Difference is one second
	t4 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 0
	})
	assert t1 >= t2
	assert t3 >= t4
}

fn test_time1_should_be_less_or_equal_to_time2_when_lt() {
	t1 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 100
	})
	// Difference is one nanosecond
	t2 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 101
	})
	t3 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 0
	})
	// Difference is one second
	t4 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     4
		nanosecond: 0
	})
	assert t1 <= t2
	assert t3 <= t4
}

fn test_time1_should_be_less_or_equal_to_time2_when_eq() {
	t1 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 100
	})
	// Difference is one nanosecond
	t2 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 100
	})
	t3 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 0
	})
	// Difference is one second
	t4 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 0
	})
	assert t1 <= t2
	assert t3 <= t4
}

fn test_time2_copied_from_time1_should_be_equal() {
	t1 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 100
	})
	t2 := new(t1)
	assert t2 == t1
}

fn test_subtract() {
	d_seconds := 3
	d_nanoseconds := 13
	duration := i64(d_seconds) * second + d_nanoseconds * nanosecond
	t1 := new(Time{
		year:       2000
		month:      5
		day:        10
		hour:       22
		minute:     11
		second:     3
		nanosecond: 100
	})
	t2 := unix_nanosecond(i64(t1.unix) + d_seconds, t1.nanosecond + d_nanoseconds)
	d1 := t2 - t1
	d2 := t1 - t2
	assert d1 > 0
	assert d1 == duration
	assert d2 < 0
	assert d2 == -duration
}

fn test_json_string_round_trips_and_accepts_unquoted_values() {
	reference := parse_iso8601('2026-02-14T09:07:06.123Z')!
	for input in [reference.to_json(), reference.format_rfc3339()]! {
		mut decoded := Time{}
		decoded.from_json_string(input)!
		assert decoded.unix() == reference.unix()
		assert decoded.format_rfc3339() == reference.format_rfc3339()
	}
	mut timestamp := Time{}
	timestamp.from_json_string('42')!
	assert timestamp.unix() == 42
	timestamp.from_json_string('"42"')!
	assert timestamp.unix() == 42
}

fn test_json_string_rejects_empty_and_short_invalid_values() {
	for input in ['', 'null', '"', '""', 'bad', '-', '--', '1-2', '+42'] {
		mut decoded := Time{}
		if _ := decoded.from_json_string(input) {
			assert false, 'accepted invalid time: ${input}'
		}
	}
}

fn test_json_string_accepts_signed_unix_timestamp_boundaries() {
	for value in [i64(0), -42, max_i64, min_i64]! {
		for input in [value.str(), '"${value}"']! {
			mut decoded := Time{}
			decoded.from_json_string(input)!
			assert decoded.unix() == value
		}
	}
}

fn test_json_string_rejects_unix_timestamp_overflow() {
	for value in ['9223372036854775808', '-9223372036854775809'] {
		for input in [value, '"${value}"'] {
			mut decoded := Time{}
			if _ := decoded.from_json_string(input) {
				assert false, 'accepted overflowing timestamp: ${input}'
			}
		}
	}
}

// RFC 9110, section 5.6.7: a two-digit year in the rfc850-date format is moved
// to the previous century only when it appears to be more than 50 years in the
// future.

// rfc850 returns an rfc850-date for 1 January of `year`, with a two-digit year.
fn rfc850(year int) string {
	return 'Monday, 01-Jan-${year % 100:02} 00:00:00 GMT'
}

fn test_two_digit_year_in_the_near_future_stays_in_the_future() {
	now_year := utc().year
	for ahead in [1, 10, 30, 50] {
		year := now_year + ahead
		r := parse_rfc2616(rfc850(year))!
		assert r.year == year, rfc850(year)
	}
}

fn test_two_digit_year_far_in_the_future_is_in_the_previous_century() {
	now_year := utc().year
	for ahead in [51, 75, 99] {
		year := now_year + ahead
		r := parse_rfc2616(rfc850(year))!
		assert r.year == year - 100, rfc850(year)
	}
}

fn test_two_digit_year_in_the_past_stays_in_the_past() {
	now_year := utc().year
	for ago in [0, 1, 25, 49] {
		year := now_year - ago
		r := parse_rfc2616(rfc850(year))!
		assert r.year == year, rfc850(year)
	}
}

fn test_rfc850_compares_the_complete_timestamp_at_the_cutoff() {
	current := new(year: 2026, month: 8, day: 12, hour: 11, minute: 34, second: 21)
	for sec in [20, 21, 22] {
		candidate := new(year: 2076, month: 8, day: 12, hour: 11, minute: 34, second: sec)
		result := rfc850_date(candidate, current)!
		expected_year := if sec == 22 { 1976 } else { 2076 }
		assert result.year == expected_year
		assert result.unix() == new(
			year:   expected_year
			month:  8
			day:    12
			hour:   11
			minute: 34
			second: sec
		).unix()
	}
}

fn test_rfc850_rolls_into_next_century_and_checks_leap_days() {
	current := new(year: 2099, month: 12, day: 31)
	assert rfc850_date(new(year: 2000, month: 1, day: 1), current)!.year == 2100
	assert rfc850_date(new(year: 2098, month: 7, day: 1), current)!.year == 2098
	leap := new(year: 2000, month: 2, day: 29)
	assert rfc850_date(leap, new(year: 1999))! == leap
	if invalid := rfc850_date(leap, current) {
		assert false, '2100 is not a leap year: ${invalid}'
	}
}
