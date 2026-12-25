module time

// now_instant returns the current exact time.
pub fn now_instant() !Instant {
	return instant_from_time(now())
}

// now_plain_date returns today's date in a calendar.
pub fn now_plain_date(calendar CalendarKind) !PlainDate {
	return plain_date_from_time(now(), calendar)
}

// now_plain_time returns the current wall-clock time.
pub fn now_plain_time() !PlainTime {
	return plain_time_from_time(now())
}

// now_plain_date_time returns the current wall-clock date-time in a calendar.
pub fn now_plain_date_time(calendar CalendarKind) !PlainDateTime {
	return plain_date_time_from_time(now(), calendar)
}

// now_zoned_date_time returns the current instant in the system zone.
pub fn now_zoned_date_time(calendar CalendarKind) !ZonedDateTime {
	loc := load_location('Local') or { fixed_zone('Local', offset()) }
	return ZonedDateTime{
		instant:  instant_from_time(now())!
		loc:      loc
		calendar: calendar
	}
}
