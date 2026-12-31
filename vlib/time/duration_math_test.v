module time

fn dm_date(year int, month int, day int) !PlainDate {
	return plain_date(DateFields{
		year:  year
		month: month
		day:   day
	}, .iso8601)
}

fn dm_nearly(a f64, b f64) bool {
	diff := if a > b { a - b } else { b - a }
	return diff < 1e-9
}

fn test_total_year_across_leap_day() {
	anchor := dm_date(2024, 2, 1)!
	d := CalendarDuration{
		years: 1
	}
	assert d.total(.year, anchor)! == 1.0
	assert d.total(.month, anchor)! == 12.0
	assert d.total(.day, anchor)! == 366.0
	assert dm_nearly(d.total(.week, anchor)!, 366.0 / 7.0)
}

fn test_total_month_from_jan_31() {
	leap_anchor := dm_date(2024, 1, 31)!
	common_anchor := dm_date(2023, 1, 31)!
	d := CalendarDuration{
		months: 1
	}
	assert d.total(.month, leap_anchor)! == 1.0
	assert d.total(.day, leap_anchor)! == 29.0
	assert d.total(.month, common_anchor)! == 1.0
	assert d.total(.day, common_anchor)! == 28.0
	assert leap_anchor.add(d)!.to_string() == '2024-02-29'
	assert common_anchor.add(d)!.to_string() == '2023-02-28'
}

fn test_total_exact_units() {
	ten_days := CalendarDuration{
		days: 10
	}
	assert ten_days.total(.day, none)! == 10.0
	assert dm_nearly(ten_days.total(.week, none)!, 10.0 / 7.0)
	mixed := CalendarDuration{
		days:  1
		hours: 12
	}
	assert mixed.total(.day, none)! == 1.5
	hours := CalendarDuration{
		hours: 36
	}
	assert hours.total(.day, none)! == 1.5
}

fn test_total_negative() {
	anchor := dm_date(2024, 3, 1)!
	d := CalendarDuration{
		years: -1
	}
	assert d.total(.year, anchor)! == -1.0
	assert d.total(.day, anchor)! == -366.0
	negative := CalendarDuration{
		days:  -1
		hours: -12
	}
	assert negative.total(.day, none)! == -1.5
}

fn test_total_requires_relative_to() {
	with_years := CalendarDuration{
		years: 1
	}
	if _ := with_years.total(.day, none) {
		assert false, 'expected an error for years without relative_to'
	} else {
		assert err.msg().contains('relative_to')
	}
	with_weeks := CalendarDuration{
		weeks: 1
	}
	if _ := with_weeks.total(.day, none) {
		assert false, 'expected an error for weeks without relative_to'
	} else {
		assert err.msg().contains('relative_to')
	}
	with_days := CalendarDuration{
		days: 1
	}
	if _ := with_days.total(.month, none) {
		assert false, 'expected an error for months without relative_to'
	} else {
		assert err.msg().contains('relative_to')
	}
}

fn test_balance_calendar_units() {
	anchor := dm_date(2024, 1, 1)!
	d := CalendarDuration{
		months: 14
		days:   3
	}
	b := d.balance(.year, anchor)!
	assert b.years == 1
	assert b.months == 2
	assert b.days == 3
	assert b.hours == 0

	by_day := d.balance(.day, anchor)!
	assert by_day.days == 428

	by_week := d.balance(.week, anchor)!
	assert by_week.weeks == 61
	assert by_week.days == 1

	time_input := CalendarDuration{
		days:  2
		hours: 25
	}
	time_bal := time_input.balance(.day, none)!
	assert time_bal.days == 3
	assert time_bal.hours == 1

	week_input := CalendarDuration{
		days: 10
	}
	week_bal := week_input.balance(.week, none)!
	assert week_bal.weeks == 1
	assert week_bal.days == 3

	month_input := CalendarDuration{
		days: 40
	}
	month_bal := month_input.balance(.month, anchor)!
	assert month_bal.months == 1
	assert month_bal.days == 9

	neg_input := CalendarDuration{
		months: -14
	}
	neg := neg_input.balance(.year, anchor)!
	assert neg.years == -1
	assert neg.months == -2
	assert neg.days == 0
}

fn test_balance_requires_relative_to() {
	with_months := CalendarDuration{
		months: 1
	}
	if _ := with_months.balance(.day, none) {
		assert false, 'expected an error for months without relative_to'
	} else {
		assert err.msg().contains('relative_to')
	}
	plain_days := CalendarDuration{
		days: 1
	}
	if _ := plain_days.balance(.month, none) {
		assert false, 'expected an error for a month result without relative_to'
	} else {
		assert err.msg().contains('relative_to')
	}
}

fn test_balance_year_remainder() {
	anchor := dm_date(2024, 1, 1)!
	input := CalendarDuration{
		days: 400
	}
	r := input.balance(.year, anchor)!
	assert r.years == 1
	assert r.months == 1
	assert r.days == 3
}

fn test_round_rejects_nanosecond_overflow() ! {
	opts := RoundOptions{ smallest_unit: .hour }
	for sign in [i64(-1), 1] {
		valid := CalendarDuration{ days: sign * 106751 }
		assert valid.round(opts, none)!.days == valid.days
		for d in [
			CalendarDuration{ days: sign * 200000, minutes: sign * 40 },
			CalendarDuration{ days: sign * 106751, hours: sign * 24 },
			CalendarDuration{ hours: sign * 3000000 },
		] {
			if _ := d.round(opts, none) {
				assert false, 'the nanosecond total is out of range'
			}
		}
	}
}

fn test_round_rejects_step_and_result_overflow() ! {
	for sign in [i64(-1), 1] {
		d := CalendarDuration{ nanoseconds: sign * max_i64 }
		mode := if sign > 0 { RoundingMode.ceil } else { RoundingMode.floor }
		if _ := d.round(RoundOptions{ smallest_unit: .hour, rounding_mode: mode }, none) {
			assert false, 'the rounded duration is out of range'
		}
		truncated := d.round(RoundOptions{ smallest_unit: .hour, rounding_mode: .trunc }, none)!
		assert truncated.days == sign * 106751
		assert truncated.hours == sign * 23
	}
	d := CalendarDuration{ hours: 1 }
	if _ := d.round(RoundOptions{ smallest_unit: .hour, increment: 3000000 }, none) {
		assert false, 'the rounding step is out of range'
	}
}

fn test_round_clock_fields() {
	hour_opts := RoundOptions{
		smallest_unit: .hour
	}
	below_half := CalendarDuration{
		hours:   1
		minutes: 29
	}
	assert below_half.round(hour_opts, none)!.hours == 1
	at_half := CalendarDuration{
		hours:   1
		minutes: 30
	}
	assert at_half.round(hour_opts, none)!.hours == 2
	carry_input := CalendarDuration{
		days:    1
		hours:   23
		minutes: 30
	}
	carry := carry_input.round(hour_opts, none)!
	assert carry.days == 2
	assert carry.hours == 0
	negative := CalendarDuration{
		hours:   -1
		minutes: -30
	}
	assert negative.round(hour_opts, none)!.hours == -2
	ceil_opts := RoundOptions{
		smallest_unit: .hour
		rounding_mode: .ceil
	}
	assert negative.round(ceil_opts, none)!.hours == -1
	floor_opts := RoundOptions{
		smallest_unit: .hour
		rounding_mode: .floor
	}
	assert negative.round(floor_opts, none)!.hours == -2
	quarter := RoundOptions{
		smallest_unit: .minute
		increment:     15
	}
	fifty := CalendarDuration{
		minutes: 50
	}
	assert fifty.round(quarter, none)!.minutes == 45
	seven_hour := RoundOptions{
		smallest_unit: .hour
		increment:     7
	}
	mixed := CalendarDuration{
		days:  1
		hours: 2
	}
	rounded_mixed := mixed.round(seven_hour, none)!
	assert rounded_mixed.days == 1
	assert rounded_mixed.hours == 4
}

fn test_round_requires_relative_to() {
	anchor := dm_date(2024, 1, 1)!
	hour_opts := RoundOptions{
		smallest_unit: .hour
	}
	d := CalendarDuration{
		years: 1
		hours: 12
	}
	r := d.round(hour_opts, anchor)!
	assert r.years == 1
	assert r.hours == 12
	if _ := d.round(hour_opts, none) {
		assert false, 'expected an error without relative_to'
	} else {
		assert err.msg().contains('relative_to')
	}
}

fn test_compare() {
	jan := dm_date(2024, 1, 1)!
	apr := dm_date(2024, 4, 1)!
	month := CalendarDuration{
		months: 1
	}
	thirty_days := CalendarDuration{
		days: 30
	}
	assert month.compare(thirty_days, jan)! == 1
	assert month.compare(thirty_days, apr)! == 0
	day := CalendarDuration{
		days: 1
	}
	day_hours := CalendarDuration{
		hours: 24
	}
	assert day.compare(day_hours, none)! == 0
	more_hours := CalendarDuration{
		hours: 25
	}
	assert more_hours.compare(day, none)! == 1
	negative_hours := CalendarDuration{
		hours: -25
	}
	negative_day := CalendarDuration{
		days: -1
	}
	assert negative_hours.compare(negative_day, none)! == -1
	with_years := CalendarDuration{
		years: 1
	}
	with_days := CalendarDuration{
		days: 365
	}
	if _ := with_years.compare(with_days, none) {
		assert false, 'expected an error without relative_to'
	} else {
		assert err.msg().contains('relative_to')
	}
}
