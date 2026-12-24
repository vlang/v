module time

const nanos_per_day = i64(86_400_000_000_000)

// PlainTime is a wall-clock time with nanosecond precision and no date or
// time zone. It is stored as nanoseconds since midnight, in 0 .. 24h-1ns.
pub struct PlainTime {
	nanos i64
}

// plain_time builds a time from clock fields.
pub fn plain_time(h int, mi int, s int, ns int) !PlainTime {
	if h < 0 || h > 23 {
		return calendar_error(.invalid_date, 'hour out of range: ${h}')
	}
	if mi < 0 || mi > 59 {
		return calendar_error(.invalid_date, 'minute out of range: ${mi}')
	}
	if s < 0 || s > 59 {
		return calendar_error(.invalid_date, 'second out of range: ${s}')
	}
	if ns < 0 || ns > 999_999_999 {
		return calendar_error(.invalid_date, 'nanosecond out of range: ${ns}')
	}
	return PlainTime{
		nanos: i64(h) * hour + i64(mi) * minute + i64(s) * second + ns
	}
}

// plain_time_from_nanoseconds builds a time from nanoseconds since midnight.
pub fn plain_time_from_nanoseconds(nanos i64) !PlainTime {
	if nanos < 0 || nanos >= nanos_per_day {
		return calendar_error(.out_of_range, 'time of day out of range: ${nanos}')
	}
	return PlainTime{
		nanos: nanos
	}
}

// plain_time_from_time reads the clock fields of a Time.
pub fn plain_time_from_time(t Time) !PlainTime {
	return plain_time(t.hour, t.minute, t.second, t.nanosecond)
}

// hour returns the hour (0..23).
pub fn (t PlainTime) hour() int {
	return int(t.nanos / hour)
}

// minute returns the minute (0..59).
pub fn (t PlainTime) minute() int {
	return int((t.nanos % hour) / minute)
}

// second returns the second (0..59).
pub fn (t PlainTime) second() int {
	return int((t.nanos % minute) / second)
}

// nanosecond returns the nanosecond within the second.
pub fn (t PlainTime) nanosecond() int {
	return int(t.nanos % second)
}

// nanoseconds returns nanoseconds since midnight.
pub fn (t PlainTime) nanoseconds() i64 {
	return t.nanos
}

// to_seconds returns whole seconds since midnight.
pub fn (t PlainTime) to_seconds() int {
	return int(t.nanos / second)
}

// plain_time_from_seconds builds a time from whole seconds since midnight.
pub fn plain_time_from_seconds(seconds int) !PlainTime {
	if seconds < 0 || i64(seconds) * second >= nanos_per_day {
		return calendar_error(.out_of_range, 'seconds of day out of range: ${seconds}')
	}
	return PlainTime{
		nanos: i64(seconds) * second
	}
}

// min returns the earlier of two times.
pub fn (t PlainTime) min(other PlainTime) PlainTime {
	return if t.nanos <= other.nanos { t } else { other }
}

// max returns the later of two times.
pub fn (t PlainTime) max(other PlainTime) PlainTime {
	return if t.nanos >= other.nanos { t } else { other }
}

// add adds a duration, wrapping around midnight.
pub fn (t PlainTime) add(d Duration) PlainTime {
	mut n := t.nanos + i64(d)
	n = floor_mod(n, nanos_per_day)
	return PlainTime{
		nanos: n
	}
}

// subtract subtracts a duration, wrapping around midnight.
pub fn (t PlainTime) subtract(d Duration) PlainTime {
	return t.add(-d)
}

// until returns the elapsed time to other, without wrapping.
pub fn (t PlainTime) until(other PlainTime) Duration {
	return Duration(other.nanos - t.nanos)
}

// equals compares the time of day.
pub fn (t PlainTime) equals(other PlainTime) bool {
	return t.nanos == other.nanos
}

// compare orders two times.
pub fn (t PlainTime) compare(other PlainTime) int {
	if t.nanos < other.nanos {
		return -1
	}
	if t.nanos > other.nanos {
		return 1
	}
	return 0
}

// == compares the time of day.
pub fn (t PlainTime) == (other PlainTime) bool {
	return t.equals(other)
}

// < compares the time of day.
pub fn (t PlainTime) < (other PlainTime) bool {
	return t.nanos < other.nanos
}

// to_string returns HH:MM:SS with the shortest fractional second.
pub fn (t PlainTime) to_string() string {
	h := t.hour()
	m := t.minute()
	s := t.second()
	frac := t.nanos % second
	mut res := '${h:02}:${m:02}:${s:02}'
	if frac != 0 {
		mut fs := '${frac:09}'
		for fs.len > 1 && fs.ends_with('0') {
			fs = fs[..fs.len - 1]
		}
		res += '.${fs}'
	}
	return res
}

// str is an alias for to_string.
pub fn (t PlainTime) str() string {
	return t.to_string()
}
