module time

// PlainDateTime is a calendar date and a wall-clock time, without a time zone.
pub struct PlainDateTime {
pub:
	date PlainDate
	time PlainTime
}

// plain_date_time combines a date and a time.
pub fn plain_date_time(date PlainDate, tm PlainTime) PlainDateTime {
	return PlainDateTime{
		date: date
		time: tm
	}
}

// plain_date_time_from_time reads a Gregorian Time into a calendar date-time.
pub fn plain_date_time_from_time(t Time, calendar CalendarKind) !PlainDateTime {
	return plain_date_time(plain_date_from_time(t, calendar)!, plain_time_from_time(t)!)
}

// fields returns the date fields in the calendar.
pub fn (dt PlainDateTime) fields() !DateFields {
	return dt.date.fields()
}

// day_of_week returns the ISO weekday.
pub fn (dt PlainDateTime) day_of_week() int {
	return dt.date.day_of_week()
}

// add adds a calendar duration. Date units are applied first in the calendar,
// then time units are added exactly, carrying whole days into the date.
pub fn (dt PlainDateTime) add(delta CalendarDuration) !PlainDateTime {
	date_delta := CalendarDuration{
		years:  delta.years
		months: delta.months
		weeks:  delta.weeks
		days:   delta.days
	}
	new_date := dt.date.add(date_delta)!
	total := dt.time.nanoseconds() + i64(delta.time_part())
	carry := floor_div(total, nanos_per_day)
	new_time := plain_time_from_nanoseconds(floor_mod(total, nanos_per_day))!
	return plain_date_time(new_date.add(CalendarDuration{
		days: carry
	})!, new_time)
}

// subtract subtracts a calendar duration.
pub fn (dt PlainDateTime) subtract(delta CalendarDuration) !PlainDateTime {
	return dt.add(delta.negated())
}

// until returns the calendar distance to other.
pub fn (dt PlainDateTime) until(other PlainDateTime, largest DateUnit) !CalendarDuration {
	if dt.date.iso_days == other.date.iso_days && dt.time.nanos == other.time.nanos {
		return CalendarDuration{}
	}
	sign := if other.date.iso_days > dt.date.iso_days
		|| (other.date.iso_days == dt.date.iso_days && other.time.nanos >= dt.time.nanos) {
		1
	} else {
		-1
	}
	start := if sign > 0 { dt } else { other }
	end := if sign > 0 { other } else { dt }
	mut end_date := end.date
	mut time_diff := end.time.nanoseconds() - start.time.nanoseconds()
	if time_diff < 0 {
		// The last day is not complete.
		end_date = end_date.subtract(CalendarDuration{
			days: 1
		})!
		time_diff += nanos_per_day
	}
	date_diff := start.date.until(end_date, largest)!
	res := CalendarDuration{
		years:       date_diff.years
		months:      date_diff.months
		weeks:       date_diff.weeks
		days:        date_diff.days
		hours:       time_diff / hour
		minutes:     (time_diff % hour) / minute
		seconds:     (time_diff % minute) / second
		nanoseconds: time_diff % second
	}
	return if sign > 0 { res } else { res.negated() }
}

// equals compares date and time, including the calendar.
pub fn (dt PlainDateTime) equals(other PlainDateTime) bool {
	return dt.date.equals(other.date) && dt.time.equals(other.time)
}

// compare orders by ISO date and then time.
pub fn (dt PlainDateTime) compare(other PlainDateTime) int {
	c := dt.date.compare(other.date)
	if c != 0 {
		return c
	}
	return dt.time.compare(other.time)
}

// == compares date and time.
pub fn (dt PlainDateTime) == (other PlainDateTime) bool {
	return dt.equals(other)
}

// to_time converts to the Gregorian time.Time type.
pub fn (dt PlainDateTime) to_time() !Time {
	base := dt.date.to_time()!
	return new(Time{
		year:       base.year
		month:      base.month
		day:        base.day
		hour:       dt.time.hour()
		minute:     dt.time.minute()
		second:     dt.time.second()
		nanosecond: dt.time.nanosecond()
	})
}

// to_string returns the RFC 9557 representation.
pub fn (dt PlainDateTime) to_string() string {
	iso := dt.date.iso_date()
	mut s := '${format_iso_date(iso.year, iso.month, iso.day)}T${dt.time.to_string()}'
	if dt.date.calendar != .iso8601 {
		s += '[u-ca=${dt.date.calendar.id()}]'
	}
	return s
}

// str is an alias for to_string.
pub fn (dt PlainDateTime) str() string {
	return dt.to_string()
}
