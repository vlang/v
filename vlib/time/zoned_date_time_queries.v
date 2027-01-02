module time

// end_of_day returns the last nanosecond of the local day.
// A day with a DST change can be shorter or longer than 24 hours.
pub fn (z ZonedDateTime) end_of_day() !ZonedDateTime {
	return z.end_of_span(z.plain_date()!, CalendarDuration{
		days: 1
	})
}

// start_of_week returns midnight of the first day of the week that starts on
// `first_day`.
pub fn (z ZonedDateTime) start_of_week(first_day Weekday) !ZonedDateTime {
	return z.start_of_date(z.first_date_of_week(first_day)!)
}

// end_of_week returns the last nanosecond of the week that starts on
// `first_day`.
pub fn (z ZonedDateTime) end_of_week(first_day Weekday) !ZonedDateTime {
	return z.end_of_span(z.first_date_of_week(first_day)!, CalendarDuration{
		days: 7
	})
}

// start_of_month returns midnight of the first day of the local month.
pub fn (z ZonedDateTime) start_of_month() !ZonedDateTime {
	return z.start_of_date(z.first_date_of_month()!)
}

// end_of_month returns the last nanosecond of the local month.
pub fn (z ZonedDateTime) end_of_month() !ZonedDateTime {
	return z.end_of_span(z.first_date_of_month()!, CalendarDuration{
		months: 1
	})
}

// start_of_year returns midnight of the first day of the local year.
pub fn (z ZonedDateTime) start_of_year() !ZonedDateTime {
	return z.start_of_date(z.first_date_of_year()!)
}

// end_of_year returns the last nanosecond of the local year.
pub fn (z ZonedDateTime) end_of_year() !ZonedDateTime {
	return z.end_of_span(z.first_date_of_year()!, CalendarDuration{
		years: 1
	})
}

// next_transition returns the next offset change after the instant.
pub fn (z ZonedDateTime) next_transition() ?ZoneChange {
	return z.loc.next_transition(z.instant.seconds)
}

// previous_transition returns the last offset change before the instant.
pub fn (z ZonedDateTime) previous_transition() ?ZoneChange {
	return z.loc.previous_transition(z.instant.seconds)
}

// to_time_zone projects the same instant into another time zone.
pub fn (z ZonedDateTime) to_time_zone(loc &Location) ZonedDateTime {
	return z.with_time_zone(loc)
}

// round rounds the wall-clock date-time to the requested unit and resolves
// the rounded wall time in the zone. A wall time that happens twice keeps the
// offset of `z` if it can.
pub fn (z ZonedDateTime) round(opts RoundOptions) !ZonedDateTime {
	rounded := (z.plain_date_time()!).round(opts)!
	later := zoned_date_time_from_plain(rounded, z.loc, .later)!
	if later.offset_seconds()! == z.offset_seconds()! {
		return later
	}
	return zoned_date_time_from_plain(rounded, z.loc, .compatible)
}

fn (z ZonedDateTime) start_of_date(date PlainDate) !ZonedDateTime {
	return zoned_date_time_from_plain(plain_date_time(date, PlainTime{}), z.loc, .compatible)
}

fn (z ZonedDateTime) first_date_of_week(first_day Weekday) !PlainDate {
	date := z.plain_date()!
	return date.subtract(CalendarDuration{
		days: i64(week_offset(date.day_of_week(), first_day))
	})
}

fn (z ZonedDateTime) first_date_of_month() !PlainDate {
	date := z.plain_date()!
	fields := date.fields()!
	return plain_date(DateFields{
		year:  fields.year
		month: fields.month
		day:   1
	}, date.calendar)
}

fn (z ZonedDateTime) first_date_of_year() !PlainDate {
	date := z.plain_date()!
	fields := date.fields()!
	return plain_date(DateFields{
		year:  fields.year
		month: 1
		day:   1
	}, date.calendar)
}

// end_of_span returns the last nanosecond before the day that is `span` after
// `first`. It adds to the nominal date, because that day can start later than
// midnight, or be skipped entirely.
fn (z ZonedDateTime) end_of_span(first PlainDate, span CalendarDuration) !ZonedDateTime {
	next := z.start_of_date(first.add(span)!)!
	return next.previous_nanosecond()
}

fn (z ZonedDateTime) previous_nanosecond() !ZonedDateTime {
	return ZonedDateTime{
		instant:  z.instant.subtract(Duration(1))!
		loc:      z.loc
		calendar: z.calendar
	}
}
