module time

fn test_plain_date_calendar_projection() {
	d := plain_date(DateFields{
		year:  1403
		month: 1
		day:   1
	}, .persian)!
	assert d.iso_days == i64(days_from_civil(2024, 3, 20))
	f := d.fields()!
	assert f.year == 1403
	assert f.month == 1
	assert f.month_code == MonthCode{
		number: 1
	}
	assert d.to_string() == '2024-03-20[u-ca=persian]'
	g := d.with_calendar(.gregory)
	assert g.iso_days == d.iso_days
	assert (g.fields()!).year == 2024
}

fn test_plain_date_add_and_until() {
	d := plain_date(DateFields{
		year:  1403
		month: 1
		day:   1
	}, .persian)!
	next := d.add(CalendarDuration{
		months: 1
	})!
	f := next.fields()!
	assert f.year == 1403
	assert f.month == 2
	diff := d.until(next, .month)!
	assert diff.months == 1
	assert diff.days == 0
}

fn test_plain_date_until_balances_months_from_leap_day() ! {
	start := parse_plain_date('2020-02-29')!
	end := parse_plain_date('2021-03-29')!
	diff := start.until(end, .year)!
	assert diff == CalendarDuration{
		years:  1
		months: 1
	}
	assert start.add(diff)! == end
	assert end.until(start, .year)! == diff.negated()
	before := parse_plain_date('2021-03-28')!
	shorter := start.until(before, .year)!
	assert shorter.months == 0
	assert shorter.days == 28
	assert start.add(shorter)! == before
	after := parse_plain_date('2021-03-30')!
	longer := start.until(after, .year)!
	assert longer.months == 1
	assert longer.days == 1
	assert start.add(longer)! == after
}

fn test_plain_date_until_honors_largest() ! {
	start := parse_plain_date('2023-01-01')!
	end := parse_plain_date('2024-03-01')!
	for unit, expected in {
		DateUnit.year:  CalendarDuration{
			years:  1
			months: 2
		}
		DateUnit.month: CalendarDuration{
			months: 14
		}
		DateUnit.week:  CalendarDuration{
			weeks: 60
			days:  5
		}
		DateUnit.day:   CalendarDuration{
			days: 425
		}
	} {
		assert start.until(end, unit)! == expected
		assert end.until(start, unit)! == expected.negated()
		assert start.add(expected)! == end
	}
	from := parse_plain_date('2023-01-01')!.to_plain_year_month()!
	to := parse_plain_date('2024-03-01')!.to_plain_year_month()!
	assert from.until(to, .year)! == CalendarDuration{
		years:  1
		months: 2
	}
	assert from.until(to, .month)! == CalendarDuration{
		months: 14
	}
}

fn test_plain_date_until_month_over_long_spans() ! {
	first := parse_plain_date('0001-01-01')!
	last := parse_plain_date('2027-01-01')!
	// This used to take minutes, because the cost was quadratic in the span.
	expected := CalendarDuration{
		months: 24312
	}
	assert first.until(last, .month)! == expected
	assert last.until(first, .month)! == expected.negated()
	assert first.to_plain_year_month()!.until(last.to_plain_year_month()!, .month)! == expected
	days := first.until(last, .day)!
	assert days.total(.month, first)! == 24312.0
	assert days.balance(.month, first)! == expected
}

fn test_plain_date_until_month_from_month_ends() ! {
	start := parse_plain_date('1624-01-31')!
	for date, expected in {
		'2024-02-28': CalendarDuration{
			months: 4800
			days:   28
		}
		'2024-02-29': CalendarDuration{
			months: 4801
		}
		'2024-03-30': CalendarDuration{
			months: 4801
			days:   30
		}
		'2024-03-31': CalendarDuration{
			months: 4802
		}
	} {
		end := parse_plain_date(date)!
		assert start.until(end, .month)! == expected, date
		assert end.until(start, .month)! == expected.negated(), date
	}
}

fn test_plain_date_until_month_with_years_of_13_months() ! {
	// 19 Hebrew years have 235 months, and 7 of the years have 13 months.
	hebrew := plain_date(DateFields{ year: 5700, month: 1, day: 30 }, .hebrew)!
	hebrew_end := plain_date(DateFields{ year: 5795, month: 1, day: 30 }, .hebrew)!
	assert hebrew.until(hebrew_end, .month)! == CalendarDuration{
		months: 5 * 235
	}
	coptic := plain_date(DateFields{ year: 1500, month: 1, day: 30 }, .coptic)!
	coptic_end := plain_date(DateFields{ year: 1700, month: 1, day: 30 }, .coptic)!
	assert coptic.until(coptic_end, .month)! == CalendarDuration{
		months: 200 * 13
	}
	// Each result must be the largest count of months that does not pass end.
	for start in [hebrew, coptic, parse_plain_date('1950-01-31')!.with_calendar(.chinese)] {
		for days in [383, 384, 385, 7000, 7001, 7029, 7030] {
			end := start.add(CalendarDuration{ days: days })!
			diff := start.until(end, .month)!
			assert start.add(diff)! == end
			assert end.until(start, .month)! == diff.negated()
			next := start.add(CalendarDuration{ months: diff.months + 1 })!
			assert next.iso_days > end.iso_days
		}
	}
}

fn test_plain_date_until_month_rejects_end_outside_start_calendar() ! {
	end := parse_plain_date('9999-12-31')!
	for calendar in [CalendarKind.persian, .chinese] {
		start := parse_plain_date('2026-01-31')!.with_calendar(calendar)
		if diff := start.until(end, .month) {
			assert false, '${calendar}: expected an error, got ${diff}'
		} else {
			assert err.msg().contains('out of range'), err.msg()
		}
	}
}

fn test_plain_date_time_until_with_an_incomplete_last_day() ! {
	start := parse_plain_date_time('2023-01-15T12:00:00')!
	end := parse_plain_date_time('2023-02-15T06:00:00')!
	for unit in [DateUnit.year, .month] {
		diff := start.until(end, unit)!
		assert diff == CalendarDuration{
			days:  30
			hours: 18
		}
		assert start.add(diff)! == end
		assert end.until(start, unit)! == diff.negated()
	}
}

fn test_plain_time_parse_and_format() {
	t := plain_time(12, 34, 56, 789_000_000)!
	assert t.hour() == 12
	assert t.minute() == 34
	assert t.second() == 56
	assert t.nanosecond() == 789_000_000
	assert t.to_string() == '12:34:56.789'
	p := parse_plain_time('12:34:56.789')!
	assert p == t
	assert (parse_plain_time('23:59')!).to_string() == '23:59:00'
}

fn test_instant_parse_and_format() {
	i := instant_from_unix(0, 0)!
	assert i.to_string() == '1970-01-01T00:00:00Z'
	p := parse_instant('2024-03-20T12:00:00+03:30')!
	assert p.unix() == i64(days_from_civil(2024, 3, 20)) * seconds_per_day + 8 * seconds_per_hour + 30 * seconds_per_minute
	assert parse_instant(p.to_string())!.equals(p)
}

fn test_instant_nanosecond_bounds() {
	epoch := instant_from_unix(0, 0)!
	first := instant_from_unix(-9_223_372_037, 145_224_192)!
	last := instant_from_unix(9_223_372_036, 854_775_807)!
	assert first.epoch_nanoseconds()! == min_i64
	assert last.epoch_nanoseconds()! == max_i64
	assert epoch.until(first)! == Duration(min_i64)
	assert epoch.until(last)! == Duration(max_i64)
	assert first.subtract(Duration(min_i64))! == epoch
	before := first.subtract(nanosecond)!
	after := last.add(nanosecond)!
	if _ := before.epoch_nanoseconds() {
		assert false, 'accepted one nanosecond below min_i64'
	}
	if _ := after.epoch_nanoseconds() {
		assert false, 'accepted one nanosecond above max_i64'
	}
	if _ := first.until(epoch) {
		assert false, 'accepted a duration larger than max_i64'
	}
	assert first.since(epoch)! == Duration(min_i64)
	if _ := epoch.since(first) {
		assert false, 'accepted a duration larger than max_i64'
	}
}

fn test_zoned_date_time_tehran() {
	z := parse_zoned_date_time('2024-03-20T12:00:00+03:30[Asia/Tehran][u-ca=persian]')!
	assert z.calendar == .persian
	assert z.time_zone_id() == 'Asia/Tehran'
	assert z.offset()! == '+03:30'
	f := (z.plain_date_time()!).date.fields()!
	assert f.year == 1403
	assert f.month == 1
	assert f.day == 1
}

fn test_dst_gap_and_overlap() {
	ny := load_location('America/New_York')!
	gap := i64(days_from_civil(2024, 3, 10)) * seconds_per_day + 2 * seconds_per_hour + 30 * seconds_per_minute
	resolved := ny.resolve_local(gap, .compatible)!
	local := ny.unix_nanosecond_to_local(resolved, 0)!
	assert local.hour == 3
	assert local.minute == 30

	overlap := i64(days_from_civil(2024, 11, 3)) * seconds_per_day + 1 * seconds_per_hour + 30 * seconds_per_minute
	earlier := ny.resolve_local(overlap, .earlier)!
	later := ny.resolve_local(overlap, .later)!
	compatible := ny.resolve_local(overlap, .compatible)!
	assert compatible == earlier
	assert later - earlier == seconds_per_hour
	ny.resolve_local(overlap, .reject) or { assert err.msg().contains('ambiguous') }
}
