module time

// ZonedDateTime is an exact instant together with a time zone and a calendar.
// The instant decides ordering; the zone projects it to a wall clock, and the
// calendar names that wall-clock date.
pub struct ZonedDateTime {
	instant Instant
	loc     &Location
pub:
	calendar CalendarKind
}

// zoned_date_time combines an instant, a location and a calendar.
pub fn zoned_date_time(instant Instant, loc &Location, calendar CalendarKind) ZonedDateTime {
	return ZonedDateTime{
		instant:  instant
		loc:      loc
		calendar: calendar
	}
}

// zoned_date_time_from_plain resolves a wall-clock date-time in a zone.
pub fn zoned_date_time_from_plain(dt PlainDateTime, loc &Location, disambiguation Disambiguation) !ZonedDateTime {
	iso := dt.date.iso_date()
	local_unix := i64(days_from_civil(iso.year, iso.month, iso.day)) * seconds_per_day +
		dt.time.nanoseconds() / 1_000_000_000
	inst := loc.resolve_local(local_unix, disambiguation)!
	return ZonedDateTime{
		instant:  instant_from_unix(inst, dt.time.nanosecond())!
		loc:      loc
		calendar: dt.date.calendar
	}
}

// zoned_date_time_from_time keeps the location of a Time, or uses a fixed
// offset when the Time has none.
pub fn zoned_date_time_from_time(t Time, calendar CalendarKind) !ZonedDateTime {
	loc := t.location() or {
		offset_seconds := if zone := t.zone() { zone.offset } else { offset() }
		fixed_zone(format_zone_offset(offset_seconds), offset_seconds)
	}
	return ZonedDateTime{
		instant:  instant_from_time(t)!
		loc:      loc
		calendar: calendar
	}
}

// instant returns the exact instant.
pub fn (z ZonedDateTime) to_instant() Instant {
	return z.instant
}

// time_zone_id returns the location identifier.
pub fn (z ZonedDateTime) time_zone_id() string {
	return z.loc.name
}

// offset_seconds returns the UTC offset in force at the instant.
pub fn (z ZonedDateTime) offset_seconds() !int {
	return z.loc.offset_at(z.instant.seconds)
}

// offset returns the UTC offset as an ISO 8601 string.
pub fn (z ZonedDateTime) offset() !string {
	return format_zone_offset(z.offset_seconds()!)
}

// local returns the wall-clock Time in the zone.
pub fn (z ZonedDateTime) local() !Time {
	return z.loc.unix_nanosecond_to_local(z.instant.seconds, z.instant.nanosecond)
}

// plain_date_time returns the wall-clock calendar date-time.
pub fn (z ZonedDateTime) plain_date_time() !PlainDateTime {
	return plain_date_time_from_time(z.local()!, z.calendar)
}

// plain_date returns the wall-clock calendar date.
pub fn (z ZonedDateTime) plain_date() !PlainDate {
	return (z.plain_date_time()!).date
}

// plain_time returns the wall-clock time.
pub fn (z ZonedDateTime) plain_time() !PlainTime {
	return (z.plain_date_time()!).time
}

// with_time_zone keeps the instant and changes the projection zone.
pub fn (z ZonedDateTime) with_time_zone(loc &Location) ZonedDateTime {
	return ZonedDateTime{
		instant:  z.instant
		loc:      loc
		calendar: z.calendar
	}
}

// with_calendar keeps the instant and zone and changes the calendar.
pub fn (z ZonedDateTime) with_calendar(calendar CalendarKind) ZonedDateTime {
	return ZonedDateTime{
		instant:  z.instant
		loc:      z.loc
		calendar: calendar
	}
}

// start_of_day returns the first instant of the local date, which may not be
// midnight when a transition skips it.
pub fn (z ZonedDateTime) start_of_day() !ZonedDateTime {
	iso := (z.plain_date_time()!).date.iso_date()
	midnight := i64(days_from_civil(iso.year, iso.month, iso.day)) * seconds_per_day
	inst := z.loc.resolve_local(midnight, .compatible)!
	return ZonedDateTime{
		instant:  instant_from_unix(inst, 0)!
		loc:      z.loc
		calendar: z.calendar
	}
}

// hours_in_day returns the length of the local day, which can differ from 24.
pub fn (z ZonedDateTime) hours_in_day() !f64 {
	start := z.start_of_day()!
	pdt := start.plain_date_time()!
	next_date := pdt.date.add(CalendarDuration{
		days: 1
	})!
	next := zoned_date_time_from_plain(plain_date_time(next_date, PlainTime{}), z.loc,
		.compatible)!
	return f64(next.instant.seconds - start.instant.seconds) / f64(seconds_per_hour)
}

// add moves by calendar units in the wall clock and by time units exactly.
pub fn (z ZonedDateTime) add(delta CalendarDuration) !ZonedDateTime {
	mut res := z
	if delta.has_date() {
		pdt := z.plain_date_time()!
		date_part := CalendarDuration{
			years:  delta.years
			months: delta.months
			weeks:  delta.weeks
			days:   delta.days
		}
		next := pdt.add(date_part)!
		res = zoned_date_time_from_plain(next, z.loc, .compatible)!
	}
	if delta.has_time() {
		res = ZonedDateTime{
			...res
			instant: res.instant.add(delta.time_part())!
		}
	}
	return res
}

// subtract moves backwards.
pub fn (z ZonedDateTime) subtract(delta CalendarDuration) !ZonedDateTime {
	return z.add(delta.negated())
}

// until counts whole calendar units and then the exact remainder.
// This is correct across DST transitions but linear in the number of units,
// except for months.
pub fn (z ZonedDateTime) until(other ZonedDateTime, largest DateUnit) !CalendarDuration {
	sign := if other.instant.compare(z.instant) >= 0 { i64(1) } else { i64(-1) }
	start := if sign > 0 { z } else { other }
	end := if sign > 0 { other } else { z }
	mut cursor := start
	mut years := i64(0)
	mut months := i64(0)
	mut weeks := i64(0)
	mut days := i64(0)
	if largest == .year {
		for years < 1_000_000 {
			next := start.add(CalendarDuration{
				years: years + 1
			}) or { break }
			if next.instant.compare(end.instant) > 0 {
				break
			}
			cursor = next
			years++
		}
	}
	if largest == .year || largest == .month {
		// Count from start, as add does: a step through a shorter month would
		// lose the end of the month. add walks the years in between, so use a
		// binary search. No calendar averages less than 28 days per month.
		seconds := end.instant.seconds - cursor.instant.seconds
		mut too_many := seconds / (28 * seconds_per_day) + 4
		for months + 1 < too_many {
			middle := (months + too_many) / 2
			next := start.add(CalendarDuration{
				years:  years
				months: middle
			}) or {
				too_many = middle
				continue
			}
			if next.instant.compare(end.instant) > 0 {
				too_many = middle
			} else {
				cursor = next
				months = middle
			}
		}
	}
	if largest == .week {
		for weeks < 1_000_000 {
			next := start.add(CalendarDuration{
				weeks: weeks + 1
			}) or { break }
			if next.instant.compare(end.instant) > 0 {
				break
			}
			cursor = next
			weeks++
		}
	}
	for days < 1_000_000 {
		next := start.add(CalendarDuration{
			years:  years
			months: months
			weeks:  weeks
			days:   days + 1
		}) or { break }
		if next.instant.compare(end.instant) > 0 {
			break
		}
		cursor = next
		days++
	}
	rem := cursor.instant.until(end.instant)!
	res := CalendarDuration{
		years:       years
		months:      months
		weeks:       weeks
		days:        days
		hours:       i64(rem) / hour
		minutes:     (i64(rem) % hour) / minute
		seconds:     (i64(rem) % minute) / second
		nanoseconds: i64(rem) % second
	}
	return if sign > 0 { res } else { res.negated() }
}

// equals compares instant, zone name and calendar.
pub fn (z ZonedDateTime) equals(other ZonedDateTime) bool {
	return z.instant.equals(other.instant) && z.loc.name == other.loc.name
		&& z.calendar == other.calendar
}

// compare orders by instant only.
pub fn (z ZonedDateTime) compare(other ZonedDateTime) int {
	return z.instant.compare(other.instant)
}

// == compares instant, zone and calendar.
pub fn (z ZonedDateTime) == (other ZonedDateTime) bool {
	return z.equals(other)
}

// to_string returns the RFC 9557 representation.
pub fn (z ZonedDateTime) to_string() !string {
	local := z.local()!
	off := z.offset()!
	mut res := format_iso_date(local.year, local.month, local.day) + 'T'
	res += '${local.hour:02}:${local.minute:02}:${local.second:02}'
	if local.nanosecond != 0 {
		mut fs := '${local.nanosecond:09}'
		for fs.len > 1 && fs.ends_with('0') {
			fs = fs[..fs.len - 1]
		}
		res += '.${fs}'
	}
	res += '${off}[${z.loc.name}]'
	if z.calendar != .iso8601 {
		res += '[u-ca=${z.calendar.id()}]'
	}
	return res
}

// str is an alias for to_string.
pub fn (z ZonedDateTime) str() string {
	return z.to_string() or { '' }
}

fn format_zone_offset(offset int) string {
	sign := if offset < 0 { '-' } else { '+' }
	a := if offset < 0 { -offset } else { offset }
	h := a / seconds_per_hour
	m := (a % seconds_per_hour) / seconds_per_minute
	s := a % seconds_per_minute
	if s != 0 {
		return '${sign}${h:02}:${m:02}:${s:02}'
	}
	return '${sign}${h:02}:${m:02}'
}
