module time

// date_queries.v derives boundaries, week numbers, comparisons and Temporal
// projections from a PlainDate. Methods that must resolve calendar fields are
// fallible: a day outside a calendar's supported range returns a
// CalendarError instead of a silently wrong date.

// iso_weekday returns the ISO weekday (Monday = 1 ... Sunday = 7) of an ISO
// day number, where day 0 is 1970-01-01, a Thursday.
fn iso_weekday(iso_days i64) int {
	return int(floor_mod(iso_days + 3, 7)) + 1
}

// week_offset returns how many days after `first_day` a weekday falls.
fn week_offset(weekday int, first_day Weekday) int {
	return (weekday - int(first_day) + 7) % 7
}

// checked_min_days validates the CLDR minimal days in the first week (1..7).
fn checked_min_days(min_days int) !int {
	if min_days < 1 || min_days > 7 {
		return calendar_error(.invalid_date, 'min_days must be between 1 and 7: ${min_days}')
	}
	return min_days
}

// raw_week_number returns the CLDR week number of a 1-based day of the year
// before wrapping at the year boundary. 0 means the day is still in the last
// week of the previous year, and a value above the year's week count means
// the first week of the next year.
fn raw_week_number(day_of_year int, jan1_weekday int, first_day Weekday, min_days int) int {
	offset := week_offset(jan1_weekday, first_day)
	mut week := (day_of_year + offset - 1) / 7
	if 7 - offset >= min_days {
		week++
	}
	return week
}

// weeks_in_calendar_year counts the weeks owned by `year` under the CLDR
// rules. The last week of a year can be week 1 of the next one; it is counted
// only once.
fn weeks_in_calendar_year(k CalendarKind, year int, first_day Weekday, min_days int) !int {
	start := k.from_date(DateFields{
		year:  year
		month: 1
		day:   1
	})!
	end := k.from_date(DateFields{
		year:  year + 1
		month: 1
		day:   1
	})!
	days := int(end - start)
	mut weeks := raw_week_number(days, iso_weekday(start), first_day, min_days)
	next_offset := week_offset(iso_weekday(end), first_day)
	// The week containing the next January 1 belongs to the next year only
	// when it starts before it and has enough days there.
	if next_offset != 0 && 7 - next_offset >= min_days {
		weeks--
	}
	return weeks
}

// week_info returns the CLDR week number and the year that owns the week.
fn (d PlainDate) week_info(first_day Weekday, min_days int) !(int, int) {
	checked := checked_min_days(min_days)!
	f := d.fields()!
	start := d.calendar.from_date(DateFields{
		year:  f.year
		month: 1
		day:   1
	})!
	day_of_year := int(d.iso_days - start) + 1
	week := raw_week_number(day_of_year, iso_weekday(start), first_day, checked)
	if week == 0 {
		last := weeks_in_calendar_year(d.calendar, f.year - 1, first_day, checked)!
		return last, f.year - 1
	}
	year_weeks := weeks_in_calendar_year(d.calendar, f.year, first_day, checked)!
	if week > year_weeks {
		return 1, f.year + 1
	}
	return week, f.year
}

// start_of_month returns the first day of the date's month.
pub fn (d PlainDate) start_of_month() !PlainDate {
	f := d.fields()!
	return plain_date(DateFields{
		year:  f.year
		month: f.month
		day:   1
	}, d.calendar)
}

// end_of_month returns the last day of the date's month.
pub fn (d PlainDate) end_of_month() !PlainDate {
	f := d.fields()!
	day := d.calendar.days_in_month(f)!
	return plain_date(DateFields{
		year:  f.year
		month: f.month
		day:   day
	}, d.calendar)
}

// start_of_year returns the first day of the date's calendar year.
pub fn (d PlainDate) start_of_year() !PlainDate {
	f := d.fields()!
	return plain_date(DateFields{
		year:  f.year
		month: 1
		day:   1
	}, d.calendar)
}

// end_of_year returns the last day of the date's calendar year.
pub fn (d PlainDate) end_of_year() !PlainDate {
	f := d.fields()!
	months := d.calendar.months_in_year(f.year)
	if months < 1 {
		return calendar_error(.invalid_date, 'year ${f.year} has no months')
	}
	day := d.calendar.days_in_month(DateFields{
		year:  f.year
		month: months
		day:   1
	})!
	return plain_date(DateFields{
		year:  f.year
		month: months
		day:   day
	}, d.calendar)
}

// start_of_week returns the first day of the week containing the date.
// `first_day` is the day the week starts on: .monday for ISO 8601 weeks,
// .sunday for the United States and .saturday for Iran.
pub fn (d PlainDate) start_of_week(first_day Weekday) !PlainDate {
	offset := week_offset(d.day_of_week(), first_day)
	return plain_date_from_iso_days(d.iso_days - offset, d.calendar)
}

// end_of_week returns the last day of the week containing the date.
pub fn (d PlainDate) end_of_week(first_day Weekday) !PlainDate {
	offset := week_offset(d.day_of_week(), first_day)
	return plain_date_from_iso_days(d.iso_days - offset + 6, d.calendar)
}

// weeks_in_month counts the weeks of the date's month with the CLDR rules:
// the first week is the first one with at least `min_days` days in the month,
// and a trailing partial week is still counted. `first_day` is the first day
// of the week and `min_days` must be 1..7.
pub fn (d PlainDate) weeks_in_month(first_day Weekday, min_days int) !int {
	checked := checked_min_days(min_days)!
	f := d.fields()!
	start := d.calendar.from_date(DateFields{
		year:  f.year
		month: f.month
		day:   1
	})!
	days := d.calendar.days_in_month(f)!
	offset := week_offset(iso_weekday(start), first_day)
	mut weeks := (days + offset - 1) / 7
	if 7 - offset >= checked {
		weeks++
	}
	return weeks
}

// weeks_in_year counts the weeks owned by the date's calendar year.
pub fn (d PlainDate) weeks_in_year(first_day Weekday, min_days int) !int {
	checked := checked_min_days(min_days)!
	return weeks_in_calendar_year(d.calendar, d.year()!, first_day, checked)
}

// week_of_year returns the CLDR week number of the date. The first week is
// the first one with at least `min_days` days in the year, so the result can
// be the last week of the previous year or 1 for a day in the next year.
pub fn (d PlainDate) week_of_year(first_day Weekday, min_days int) !int {
	week, _ := d.week_info(first_day, min_days)!
	return week
}

// year_of_week returns the year that owns the date's week. It differs from
// the calendar year near January 1 and December 31.
pub fn (d PlainDate) year_of_week(first_day Weekday, min_days int) !int {
	_, year := d.week_info(first_day, min_days)!
	return year
}

// quarter returns the 1-based quarter of the date's month. A leap month of a
// 13-month calendar falls in quarter 5.
pub fn (d PlainDate) quarter() !int {
	return (d.month()! - 1) / 3 + 1
}

// is_weekend reports whether the date's weekday is in `weekend`.
pub fn (d PlainDate) is_weekend(weekend []Weekday) bool {
	wd := d.day_of_week()
	for day in weekend {
		if int(day) == wd {
			return true
		}
	}
	return false
}

// is_weekday reports whether the date's weekday is not in `weekend`.
pub fn (d PlainDate) is_weekday(weekend []Weekday) bool {
	return !d.is_weekend(weekend)
}

// min returns the earlier of the two dates, ignoring the calendar.
pub fn (d PlainDate) min(other PlainDate) PlainDate {
	return if other.iso_days < d.iso_days { other } else { d }
}

// max returns the later of the two dates, ignoring the calendar.
pub fn (d PlainDate) max(other PlainDate) PlainDate {
	return if other.iso_days > d.iso_days { other } else { d }
}

// is_same_day reports whether both dates are the same ISO day, whatever
// their calendars.
pub fn (d PlainDate) is_same_day(other PlainDate) bool {
	return d.iso_days == other.iso_days
}

// is_same_month reports whether both dates are in the same month. Dates of
// different calendars are never in the same month.
pub fn (d PlainDate) is_same_month(other PlainDate) !bool {
	if d.calendar != other.calendar {
		return false
	}
	a := d.fields()!
	b := other.fields()!
	return a.year == b.year && a.month == b.month
}

// is_same_year reports whether both dates are in the same year. Dates of
// different calendars are never in the same year.
pub fn (d PlainDate) is_same_year(other PlainDate) !bool {
	if d.calendar != other.calendar {
		return false
	}
	a := d.fields()!
	b := other.fields()!
	return a.year == b.year
}

// is_equal_calendar reports whether both dates use the same calendar.
pub fn (d PlainDate) is_equal_calendar(other PlainDate) bool {
	return d.calendar == other.calendar
}

// to_plain_date_time combines the date with a wall-clock time.
pub fn (d PlainDate) to_plain_date_time(tm PlainTime) PlainDateTime {
	return plain_date_time(d, tm)
}

// to_plain_year_month drops the day and keeps the year and month.
pub fn (d PlainDate) to_plain_year_month() !PlainYearMonth {
	return plain_year_month(d.fields()!, d.calendar)
}

// to_plain_month_day drops the year and keeps the month and day.
pub fn (d PlainDate) to_plain_month_day() !PlainMonthDay {
	return plain_month_day(d.fields()!, d.calendar)
}
