import os
import time

fn testsuite_begin() {
	os.setenv('ZONEINFO', os.join_path(@VEXEROOT, 'vlib', 'time', 'tzdata', 'zoneinfo.zip'), true)
}

fn zoned_local(loc &time.Location, year int, month int, day int, hour int, minute int) time.ZonedDateTime {
	date := time.plain_date(time.DateFields{
		year:  year
		month: month
		day:   day
	}, .iso8601) or { panic(err) }
	tm := time.plain_time(hour, minute, 0, 0) or { panic(err) }
	return time.zoned_date_time_from_plain(time.plain_date_time(date, tm), loc, .compatible) or {
		panic(err)
	}
}

fn assert_wall(z time.ZonedDateTime, year int, month int, day int, hour int, minute int,
	second int, nanosecond int) {
	t := z.local() or { panic(err) }
	assert t.year == year
	assert t.month == month
	assert t.day == day
	assert t.hour == hour
	assert t.minute == minute
	assert t.second == second
	assert t.nanosecond == nanosecond
}

fn test_end_of_span_when_the_day_starts_after_midnight() {
	// On 2024-03-10 the clocks in Havana went from 00:00 to 01:00.
	havana := time.load_location('America/Havana')!
	z := zoned_local(havana, 2024, 3, 10, 12, 0)
	assert_wall(z.start_of_day()!, 2024, 3, 10, 1, 0, 0, 0)
	assert_wall(z.end_of_day()!, 2024, 3, 10, 23, 59, 59, 999_999_999)
	assert_wall(z.end_of_week(.sunday)!, 2024, 3, 16, 23, 59, 59, 999_999_999)
	assert_wall(z.end_of_month()!, 2024, 3, 31, 23, 59, 59, 999_999_999)
}

fn test_zoned_until_keeps_the_end_of_the_month() {
	utc := time.load_location('UTC')!
	start := zoned_local(utc, 2023, 1, 31, 12, 0)
	end := zoned_local(utc, 2023, 3, 31, 12, 0)
	assert start.until(end, .month)! == time.CalendarDuration{
		months: 2
	}
	assert end.until(start, .month)! == time.CalendarDuration{
		months: -2
	}
	leap_day := zoned_local(utc, 2020, 2, 29, 12, 0)
	later := zoned_local(utc, 2024, 3, 1, 12, 0)
	diff := leap_day.until(later, .year)!
	assert diff == time.CalendarDuration{
		years: 4
		days:  1
	}
	assert leap_day.add(diff)!.to_instant() == later.to_instant()
}

fn test_end_of_week_when_its_first_day_was_skipped() {
	// Friday 2011-12-30 does not exist in Apia.
	apia := time.load_location('Pacific/Apia')!
	z := zoned_local(apia, 2012, 1, 3, 12, 0)
	assert_wall(z.start_of_week(.friday)!, 2011, 12, 31, 0, 0, 0, 0)
	assert_wall(z.end_of_week(.friday)!, 2012, 1, 5, 23, 59, 59, 999_999_999)
}

fn test_zoned_until_counts_months_over_a_long_span() {
	utc := time.load_location('UTC')!
	start := zoned_local(utc, 1900, 1, 31, 12, 0)
	end := zoned_local(utc, 2900, 3, 1, 11, 0)
	diff := start.until(end, .month)!
	assert diff == time.CalendarDuration{
		months: 12_001
		hours:  23
	}
	assert end.until(start, .month)! == diff.negated()
	// 19 Hebrew years are always 235 months.
	first := time.plain_date(time.DateFields{ year: 5700, month: 1, day: 30 }, .hebrew)!
	last := time.plain_date(time.DateFields{ year: 5700 + 19 * 6, month: 1, day: 30 }, .hebrew)!
	noon := time.plain_time(12, 0, 0, 0)!
	a := time.zoned_date_time_from_plain(first.to_plain_date_time(noon), utc, .compatible)!
	b := time.zoned_date_time_from_plain(last.to_plain_date_time(noon), utc, .compatible)!
	assert a.until(b, .month)! == time.CalendarDuration{
		months: 235 * 6
	}
	assert b.until(a, .month)! == time.CalendarDuration{
		months: -235 * 6
	}
}

fn test_transition_lookup() {
	ny := time.load_location('America/New_York')!
	at := ny.transition_at(i64(1_710_054_000)) or { panic('missing transition') }
	assert at.at == i64(1_710_054_000)
	assert at.before.offset == -18_000
	assert at.after.offset == -14_400
	assert at.after.is_dst
	prev := ny.transition_at(i64(1_710_053_999)) or { panic('missing previous transition') }
	assert prev.at == i64(1_699_164_000)
	assert prev.before.offset == -14_400
	assert prev.after.offset == -18_000
	next := ny.next_transition(i64(1_717_200_000)) or { panic('missing next transition') }
	assert next.at == i64(1_730_613_600)
	previous := ny.previous_transition(i64(1_717_200_000)) or {
		panic('missing previous transition')
	}
	assert previous.at == i64(1_710_054_000)
	// Before the first recorded transition nothing is known.
	if _ := ny.transition_at(i64(-4_000_000_000)) {
		assert false, 'prehistory should have no transition'
	}
	if _ := ny.previous_transition(i64(-4_000_000_000)) {
		assert false, 'prehistory should have no previous transition'
	}
}

fn test_new_york_spring_gap() {
	ny := time.load_location('America/New_York')!
	gap := i64(1_710_037_800) // 2024-03-10 02:30 wall clock
	assert ny.possible_instants(gap).len == 0
	assert ny.resolve_local(gap, .earlier)! == i64(1_710_052_200)
	assert ny.resolve_local(gap, .compatible)! == i64(1_710_055_800)
	assert ny.resolve_local(gap, .later)! == i64(1_710_055_800)
	ny.resolve_local(gap, .reject) or { assert err.msg().contains('does not exist') }
	change := ny.transition_at(i64(1_710_054_000)) or { panic('missing spring transition') }
	assert change.at == i64(1_710_054_000)
	assert change.before.offset == -18_000
	assert change.after.offset == -14_400
}

fn test_new_york_fall_overlap() {
	ny := time.load_location('America/New_York')!
	overlap := i64(1_730_597_400) // 2024-11-03 01:30 wall clock
	instants := ny.possible_instants(overlap)
	assert instants == [i64(1_730_611_800), i64(1_730_615_400)]
	assert ny.resolve_local(overlap, .earlier)! == instants[0]
	assert ny.resolve_local(overlap, .later)! == instants[1]
	ny.resolve_local(overlap, .reject) or { assert err.msg().contains('ambiguous') }
	z := zoned_local(ny, 2024, 11, 3, 12, 0)
	assert z.hours_in_day()! == 25.0
	assert_wall(z.end_of_day()!, 2024, 11, 3, 23, 59, 59, 999_999_999)
}

fn test_lord_howe_half_hour_dst() {
	lh := time.load_location('Australia/Lord_Howe')!
	gap := i64(1_728_180_900) // 2024-10-06 02:15 wall clock
	assert lh.possible_instants(gap).len == 0
	assert lh.resolve_local(gap, .earlier)! == i64(1_728_141_300)
	assert lh.resolve_local(gap, .compatible)! == i64(1_728_143_100)
	start := lh.transition_at(i64(1_728_142_200)) or { panic('missing transition') }
	assert start.before.offset == 37_800
	assert start.after.offset == 39_600
	overlap := i64(1_712_454_300) // 2024-04-07 01:45 wall clock
	assert lh.possible_instants(overlap) == [i64(1_712_414_700), i64(1_712_416_500)]
	bounds_start, bounds_end := lh.offset_bounds(overlap) or { panic('missing bounds') }
	assert bounds_start == i64(1_712_415_600)
	assert bounds_end == i64(1_728_142_200)
}

fn test_tehran_transitions() {
	tehran := time.load_location('Asia/Tehran')!
	gap := i64(1_616_373_000) // 2021-03-22 00:30 wall clock
	assert tehran.possible_instants(gap).len == 0
	assert tehran.resolve_local(gap, .earlier)! == i64(1_616_356_800)
	assert tehran.resolve_local(gap, .compatible)! == i64(1_616_360_400)
	change := tehran.transition_at(i64(1_616_358_600)) or { panic('missing transition') }
	assert change.at == i64(1_616_358_600)
	assert change.before.offset == 12_600
	assert change.after.offset == 16_200
	// Iran stopped observing DST in 2022, so the POSIX tail has no changes.
	after_2022 := i64(1_663_788_600)
	if _ := tehran.next_transition(after_2022) {
		assert false, 'Tehran should have no transition after 2022'
	}
	last := tehran.transition_at(i64(1_704_067_200)) or { panic('missing last transition') }
	assert last.at == after_2022
	assert last.after.offset == 12_600
	if _, _ := tehran.offset_bounds(i64(1_704_067_200)) {
		assert false, 'Tehran bounds should be unbounded after 2022'
	}
}

fn test_apia_skipped_day() {
	apia := time.load_location('Pacific/Apia')!
	skip := i64(1_325_239_200) // 2011-12-30 10:00 UTC
	change := apia.transition_at(skip) or { panic('missing skipped-day transition') }
	assert change.at == skip
	assert change.before.offset == -36_000
	assert change.after.offset == 50_400
	wall := i64(1_325_246_400) // 2011-12-30 12:00 wall clock, which never existed
	assert apia.possible_instants(wall).len == 0
	assert apia.resolve_local(wall, .earlier)! == i64(1_325_196_000)
	assert apia.resolve_local(wall, .compatible)! == i64(1_325_282_400)
	next := apia.next_transition(skip) or { panic('missing next transition') }
	assert next.at == i64(1_333_202_400)
}

fn test_fixed_zone_has_no_transitions() {
	loc := time.fixed_zone('UTC+05:30', 19_800)
	local := i64(1_704_067_200)
	assert loc.possible_instants(local) == [i64(1_704_047_400)]
	if _ := loc.transition_at(local) {
		assert false, 'fixed zone should have no transition'
	}
	if _ := loc.next_transition(local) {
		assert false, 'fixed zone should have no next transition'
	}
	if _ := loc.previous_transition(local) {
		assert false, 'fixed zone should have no previous transition'
	}
	if _, _ := loc.offset_bounds(local) {
		assert false, 'fixed zone should have no bounds'
	}
	for mode in [time.Disambiguation.compatible, time.Disambiguation.earlier,
		time.Disambiguation.later] {
		assert loc.resolve_local(local, mode)! == i64(1_704_047_400)
	}
}

fn test_offset_bounds() {
	ny := time.load_location('America/New_York')!
	bounds_start, bounds_end := ny.offset_bounds(i64(1_717_200_000)) or { panic('missing bounds') }
	assert bounds_start == i64(1_710_054_000)
	assert bounds_end == i64(1_730_613_600)
	// At a transition instant the range starts at that transition.
	at_start, at_end := ny.offset_bounds(i64(1_710_054_000)) or {
		panic('missing bounds at transition')
	}
	assert at_start == i64(1_710_054_000)
	assert at_end == i64(1_730_613_600)
	// Before the first recorded transition the start is unbounded.
	if _, _ := ny.offset_bounds(i64(-4_000_000_000)) {
		assert false, 'prehistory should have no bounds'
	}
}

fn test_possible_instants_counts() {
	ny := time.load_location('America/New_York')!
	// 2024-06-01 12:00 wall clock, an ordinary time.
	assert ny.possible_instants(i64(1_717_243_200)).len == 1
	// 2024-03-10 02:30 wall clock, skipped.
	assert ny.possible_instants(i64(1_710_037_800)).len == 0
	// 2024-11-03 01:30 wall clock, repeated.
	assert ny.possible_instants(i64(1_730_597_400)).len == 2
	fixed := time.fixed_zone('UTC-03:00', -10_800)
	assert fixed.possible_instants(i64(1_000_000)) == [i64(1_010_800)]
}

fn test_start_and_end_helpers() {
	ny := time.load_location('America/New_York')!
	z := zoned_local(ny, 2024, 3, 10, 12, 34)
	assert_wall(z.start_of_day()!, 2024, 3, 10, 0, 0, 0, 0)
	assert_wall(z.end_of_day()!, 2024, 3, 10, 23, 59, 59, 999_999_999)
	assert z.hours_in_day()! == 23.0
	assert_wall(z.start_of_week(.monday)!, 2024, 3, 4, 0, 0, 0, 0)
	assert_wall(z.start_of_week(.sunday)!, 2024, 3, 10, 0, 0, 0, 0)
	assert_wall(z.end_of_week(.monday)!, 2024, 3, 10, 23, 59, 59, 999_999_999)
	assert_wall(z.start_of_month()!, 2024, 3, 1, 0, 0, 0, 0)
	assert_wall(z.end_of_month()!, 2024, 3, 31, 23, 59, 59, 999_999_999)
	assert_wall(z.start_of_year()!, 2024, 1, 1, 0, 0, 0, 0)
	assert_wall(z.end_of_year()!, 2024, 12, 31, 23, 59, 59, 999_999_999)
	if change := z.next_transition() {
		assert change.at == i64(1_730_613_600)
	} else {
		assert false, 'missing next transition'
	}
	if change := z.previous_transition() {
		assert change.at == i64(1_710_054_000)
	} else {
		assert false, 'missing previous transition'
	}
}

fn test_round_and_time_zone_conversion() {
	ny := time.load_location('America/New_York')!
	z := zoned_local(ny, 2024, 6, 1, 12, 34)
	rounded := z.round(time.RoundOptions{
		smallest_unit: .hour
	})!
	assert_wall(rounded, 2024, 6, 1, 13, 0, 0, 0)
	utc := time.load_location('UTC')!
	moved := z.to_time_zone(utc)
	assert moved.time_zone_id() == 'UTC'
	assert moved.to_instant() == z.to_instant()
	assert_wall(moved, 2024, 6, 1, 16, 34, 0, 0)
}

fn test_round_in_the_repeated_hour_keeps_the_offset() {
	minute := time.RoundOptions{
		smallest_unit: .minute
	}
	hour := time.RoundOptions{
		smallest_unit: .hour
	}
	for offset in ['-04:00', '-05:00'] {
		// 01:30 happens twice on this day, first at -04:00 and then at -05:00.
		z := time.parse_zoned_date_time('2024-11-03T01:30:00${offset}[America/New_York]')!
		assert z.round(minute)!.to_instant() == z.to_instant()
		before := time.parse_zoned_date_time('2024-11-03T01:10:00${offset}[America/New_York]')!
		rounded := before.round(hour)!
		assert_wall(rounded, 2024, 11, 3, 1, 0, 0, 0)
		assert rounded.offset()! == offset
	}
	// The hour after 01:30 EDT is 02:00, which happens only once.
	z := time.parse_zoned_date_time('2024-11-03T01:30:00-04:00[America/New_York]')!
	rounded := z.round(hour)!
	assert_wall(rounded, 2024, 11, 3, 2, 0, 0, 0)
	assert rounded.offset()! == '-05:00'
}
