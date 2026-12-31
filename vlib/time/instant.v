module time

const instant_max_seconds = i64(100_000_000) * seconds_per_day

// Instant is an exact point on the UTC time line, with nanosecond precision.
// It is stored as seconds plus a nanosecond in 0 .. 999_999_999, so the range
// is not limited to the ~292 years of an i64 nanosecond count.
pub struct Instant {
	seconds    i64
	nanosecond i32
}

fn normalize_instant(seconds i64, nanosecond i64) (i64, int) {
	s := seconds + floor_div(nanosecond, 1_000_000_000)
	n := floor_mod(nanosecond, 1_000_000_000)
	return s, int(n)
}

// instant_from_unix builds an instant from seconds and nanoseconds.
// Out-of-range nanoseconds are carried into the seconds.
pub fn instant_from_unix(seconds i64, nanosecond int) !Instant {
	s, n := normalize_instant(seconds, nanosecond)
	if s < -instant_max_seconds || s > instant_max_seconds {
		return calendar_error(.out_of_range, 'instant out of range: ${s}')
	}
	return Instant{
		seconds:    s
		nanosecond: i32(n)
	}
}

// instant_from_time takes the exact instant of a Time value.
pub fn instant_from_time(t Time) !Instant {
	return instant_from_unix(t.unix(), t.nanosecond)
}

// unix returns the seconds since the Unix epoch.
pub fn (i Instant) unix() i64 {
	return i.seconds
}

// nanosecond returns the nanosecond within the second.
pub fn (i Instant) nanosecond() int {
	return int(i.nanosecond)
}

// instant_nanoseconds checks both parts before forming the signed nanosecond count.
fn instant_nanoseconds(seconds i64, nanosecond i64) !i64 {
	s, ns := normalize_instant(seconds, nanosecond)
	if s < i64(-9_223_372_037) || (s == i64(-9_223_372_037) && ns < 145_224_192)
		|| s > i64(9_223_372_036) || (s == i64(9_223_372_036) && ns > 854_775_807) {
		return calendar_error(.out_of_range, 'value does not fit in i64 nanoseconds')
	}
	if s < 0 {
		// At the lower bound s * 1e9 alone would overflow before adding ns.
		return (s + 1) * 1_000_000_000 + (i64(ns) - 1_000_000_000)
	}
	return s * 1_000_000_000 + ns
}

// epoch_nanoseconds returns the nanoseconds since the epoch if they fit in i64.
pub fn (i Instant) epoch_nanoseconds() !i64 {
	return instant_nanoseconds(i.seconds, i.nanosecond)
}

// add adds a duration.
pub fn (i Instant) add(d Duration) !Instant {
	s := i.seconds + i64(d) / 1_000_000_000
	n := i64(i.nanosecond) + i64(d) % 1_000_000_000
	return instant_from_unix(s, int(n))
}

// subtract subtracts a duration without negating min_i64.
pub fn (i Instant) subtract(d Duration) !Instant {
	s := i.seconds - i64(d) / 1_000_000_000
	n := i64(i.nanosecond) - i64(d) % 1_000_000_000
	return instant_from_unix(s, int(n))
}

// until returns the exact duration to other, or an error outside the Duration range.
pub fn (i Instant) until(other Instant) !Duration {
	ns := instant_nanoseconds(other.seconds - i.seconds, i64(other.nanosecond) - i.nanosecond)!
	return Duration(ns)
}

// since returns the exact duration from other, or an error outside the Duration range.
pub fn (i Instant) since(other Instant) !Duration {
	return other.until(i)
}

// round rounds the instant to a clock unit.
// Rounding is limited to instants within about 285 years of the epoch, so
// seconds * 1e9 fits in i64.
pub fn (i Instant) round(opts RoundOptions) !Instant {
	if i.seconds > 9_000_000_000 || i.seconds < -9_000_000_000 {
		return calendar_error(.out_of_range, 'instant is too large to round to that unit')
	}
	total := i.seconds * 1_000_000_000 + i.nanosecond
	rounded := round_nanoseconds(total, opts.smallest_unit, opts.increment,
		opts.rounding_mode)
	return instant_from_unix(floor_div(rounded, 1_000_000_000), int(floor_mod(rounded,
		1_000_000_000)))
}

// equals compares the exact instant.
pub fn (i Instant) equals(other Instant) bool {
	return i.seconds == other.seconds && i.nanosecond == other.nanosecond
}

// compare orders two instants.
pub fn (i Instant) compare(other Instant) int {
	if i.seconds < other.seconds {
		return -1
	}
	if i.seconds > other.seconds {
		return 1
	}
	if i.nanosecond < other.nanosecond {
		return -1
	}
	if i.nanosecond > other.nanosecond {
		return 1
	}
	return 0
}

// == compares the exact instant.
pub fn (i Instant) == (other Instant) bool {
	return i.equals(other)
}

// < compares the exact instant.
pub fn (i Instant) < (other Instant) bool {
	return i.compare(other) < 0
}

// to_time converts to the Gregorian Time type.
pub fn (i Instant) to_time() Time {
	return unix_nanosecond(i.seconds, int(i.nanosecond))
}

// to_zoned_date_time attaches a time zone and calendar.
pub fn (i Instant) to_zoned_date_time(loc &Location, calendar CalendarKind) ZonedDateTime {
	return ZonedDateTime{
		instant:  i
		loc:      loc
		calendar: calendar
	}
}

// to_plain_date_time projects the instant into a location without keeping it.
pub fn (i Instant) to_plain_date_time(loc &Location, calendar CalendarKind) !PlainDateTime {
	local := loc.unix_nanosecond_to_local(i.seconds, int(i.nanosecond))!
	return plain_date_time_from_time(local, calendar)!
}

// to_string returns the UTC RFC 3339 form with a Z suffix.
pub fn (i Instant) to_string() string {
	day := floor_div(i.seconds, seconds_per_day)
	sod := floor_mod(i.seconds, seconds_per_day)
	y, m, d := civil_from_days(day)
	h := int(sod / seconds_per_hour)
	mi := int((sod % seconds_per_hour) / seconds_per_minute)
	s := int(sod % seconds_per_minute)
	mut res := '${format_iso_year(y)}-${m:02}-${d:02}T${h:02}:${mi:02}:${s:02}'
	if i.nanosecond != 0 {
		mut fs := '${i.nanosecond:09}'
		for fs.len > 1 && fs.ends_with('0') {
			fs = fs[..fs.len - 1]
		}
		res += '.${fs}'
	}
	return res + 'Z'
}

// str is an alias for to_string.
pub fn (i Instant) str() string {
	return i.to_string()
}
