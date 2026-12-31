module time

// Short aliases following the naming of @internationalized/date and Intl.
// They do not add behaviour; the canonical functions are parse_plain_date,
// parse_plain_time, parse_plain_date_time, parse_instant and
// parse_zoned_date_time.

// parse_date is an alias for parse_plain_date.
pub fn parse_date(s string) !PlainDate {
	return parse_plain_date(s)
}

// parse_time is an alias for parse_plain_time.
pub fn parse_time(s string) !PlainTime {
	return parse_plain_time(s)
}

// parse_date_time is an alias for parse_plain_date_time.
pub fn parse_date_time(s string) !PlainDateTime {
	return parse_plain_date_time(s)
}

// parse_absolute is an alias for parse_instant.
pub fn parse_absolute(s string) !Instant {
	return parse_instant(s)
}

// parse_zoned is an alias for parse_zoned_date_time.
pub fn parse_zoned(s string) !ZonedDateTime {
	return parse_zoned_date_time(s)
}

// to_calendar_date renames the same day in another calendar.
pub fn to_calendar_date(d PlainDate, calendar CalendarKind) PlainDate {
	return d.with_calendar(calendar)
}

// to_calendar_date_time keeps the wall-clock time and changes the calendar.
pub fn to_calendar_date_time(dt PlainDateTime, calendar CalendarKind) PlainDateTime {
	return plain_date_time(dt.date.with_calendar(calendar), dt.time)
}

// from_date reads a Gregorian Time into a calendar date.
pub fn from_date(t Time, calendar CalendarKind) !PlainDate {
	return plain_date_from_time(t, calendar)
}

// from_absolute projects an exact instant into a zone and calendar.
pub fn from_absolute(i Instant, loc &Location, calendar CalendarKind) ZonedDateTime {
	return i.to_zoned_date_time(loc, calendar)
}

// today returns the current local date in a calendar.
pub fn today(calendar CalendarKind) !PlainDate {
	return now_plain_date(calendar)
}
