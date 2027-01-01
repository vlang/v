module time

// end_of_day returns the last nanosecond of the local day.
// A day with a DST change can be shorter or longer than 24 hours.
pub fn (z ZonedDateTime) end_of_day() !ZonedDateTime {
	return (z.start_of_day()!).end_of_span(CalendarDuration{
		days: 1
	})
}

// start_of_week returns midnight of the first day of the week that starts on
// `first_day`.
pub fn (z ZonedDateTime) start_of_week(first_day Weekday) !ZonedDateTime {
	date := z.plain_date()!
	return z.start_of_date(date.subtract(CalendarDuration{
		days: i64(week_offset(date.day_of_week(), first_day))
	})!)
}

// end_of_week returns the last nanosecond of the week that starts on
// `first_day`.
pub fn (z ZonedDateTime) end_of_week(first_day Weekday) !ZonedDateTime {
	return (z.start_of_week(first_day)!).end_of_span(CalendarDuration{
		days: 7
	})
}

// start_of_month returns midnight of the first day of the local month.
pub fn (z ZonedDateTime) start_of_month() !ZonedDateTime {
	date := z.plain_date()!
	fields := date.fields()!
	first := plain_date(DateFields{
		year:  fields.year
		month: fields.month
		day:   1
	}, date.calendar)!
	return z.start_of_date(first)
}

// end_of_month returns the last nanosecond of the local month.
pub fn (z ZonedDateTime) end_of_month() !ZonedDateTime {
	return (z.start_of_month()!).end_of_span(CalendarDuration{
		months: 1
	})
}

// start_of_year returns midnight of the first day of the local year.
pub fn (z ZonedDateTime) start_of_year() !ZonedDateTime {
	date := z.plain_date()!
	fields := date.fields()!
	first := plain_date(DateFields{
		year:  fields.year
		month: 1
		day:   1
	}, date.calendar)!
	return z.start_of_date(first)
}

// end_of_year returns the last nanosecond of the local year.
pub fn (z ZonedDateTime) end_of_year() !ZonedDateTime {
	return (z.start_of_year()!).end_of_span(CalendarDuration{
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
// the rounded wall time in the zone.
pub fn (z ZonedDateTime) round(opts RoundOptions) !ZonedDateTime {
	rounded := (z.plain_date_time()!).round(opts)!
	return zoned_date_time_from_plain(rounded, z.loc, .compatible)
}

fn (z ZonedDateTime) start_of_date(date PlainDate) !ZonedDateTime {
	return zoned_date_time_from_plain(plain_date_time(date, PlainTime{}), z.loc, .compatible)
}

// end_of_span returns the last nanosecond before the day that is `span` after the
// day of z. It adds to the date, because a day can start later than midnight.
fn (z ZonedDateTime) end_of_span(span CalendarDuration) !ZonedDateTime {
	next := z.start_of_date((z.plain_date()!).add(span)!)!
	return next.previous_nanosecond()
}

fn (z ZonedDateTime) previous_nanosecond() !ZonedDateTime {
	return ZonedDateTime{
		instant:  z.instant.subtract(Duration(1))!
		loc:      z.loc
		calendar: z.calendar
	}
}
