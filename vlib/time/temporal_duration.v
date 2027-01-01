module time

import strings

// DateUnit is the largest unit used when balancing a calendar duration.
pub enum DateUnit {
	year
	month
	week
	day
}

// CalendarDuration is a duration with calendar units (years, months, weeks,
// days) and exact time units. Unlike the nanosecond-only Duration, years and
// months cannot be converted to a fixed number of days without a date.
// All fields must have the same sign, or be zero.
pub struct CalendarDuration {
pub:
	years        i64
	months       i64
	weeks        i64
	days         i64
	hours        i64
	minutes      i64
	seconds      i64
	milliseconds i64
	microseconds i64
	nanoseconds  i64
}

// has_time reports whether any unit smaller than a day is non-zero.
pub fn (d CalendarDuration) has_time() bool {
	return d.hours != 0 || d.minutes != 0 || d.seconds != 0 || d.milliseconds != 0
		|| d.microseconds != 0 || d.nanoseconds != 0
}

// time_part converts the time fields to a Duration.
// The conversion can overflow i64 for extreme inputs; callers that need the
// full range should add the fields separately.
pub fn (d CalendarDuration) time_part() Duration {
	return Duration(d.hours * hour + d.minutes * minute + d.seconds * second +
		d.milliseconds * millisecond + d.microseconds * microsecond + d.nanoseconds)
}

// has_date reports whether any calendar unit is non-zero.
pub fn (d CalendarDuration) has_date() bool {
	return d.years != 0 || d.months != 0 || d.weeks != 0 || d.days != 0
}

// is_zero reports whether every field is zero.
pub fn (d CalendarDuration) is_zero() bool {
	return !d.has_date() && !d.has_time()
}

// sign returns -1, 0 or 1.
pub fn (d CalendarDuration) sign() int {
	for v in [d.years, d.months, d.weeks, d.days, d.hours, d.minutes, d.seconds, d.milliseconds,
		d.microseconds, d.nanoseconds] {
		if v > 0 {
			return 1
		}
		if v < 0 {
			return -1
		}
	}
	return 0
}

// add adds two durations field by field. It does not balance the result.
pub fn (a CalendarDuration) add(b CalendarDuration) CalendarDuration {
	return CalendarDuration{
		years:        a.years + b.years
		months:       a.months + b.months
		weeks:        a.weeks + b.weeks
		days:         a.days + b.days
		hours:        a.hours + b.hours
		minutes:      a.minutes + b.minutes
		seconds:      a.seconds + b.seconds
		milliseconds: a.milliseconds + b.milliseconds
		microseconds: a.microseconds + b.microseconds
		nanoseconds:  a.nanoseconds + b.nanoseconds
	}
}

// subtract subtracts b field by field.
pub fn (a CalendarDuration) subtract(b CalendarDuration) CalendarDuration {
	return a.add(b.negated())
}

// negated returns the duration with every field sign-flipped.
pub fn (d CalendarDuration) negated() CalendarDuration {
	return CalendarDuration{
		years:        -d.years
		months:       -d.months
		weeks:        -d.weeks
		days:         -d.days
		hours:        -d.hours
		minutes:      -d.minutes
		seconds:      -d.seconds
		milliseconds: -d.milliseconds
		microseconds: -d.microseconds
		nanoseconds:  -d.nanoseconds
	}
}

// abs returns the duration with a positive sign.
pub fn (d CalendarDuration) abs() CalendarDuration {
	return if d.sign() < 0 { d.negated() } else { d }
}

fn duration_field(mut sb strings.Builder, value i64, suffix string) {
	if value == 0 {
		return
	}
	sb.write_string('${value}${suffix}')
}

// str returns an ISO 8601 duration such as P1Y2M3DT4H5M6.789S.
pub fn (d CalendarDuration) str() string {
	if d.is_zero() {
		return 'PT0S'
	}
	mut sb := strings.new_builder(32)
	if d.sign() < 0 {
		sb.write_u8(`-`)
	}
	a := d.abs()
	sb.write_u8(`P`)
	duration_field(mut sb, a.years, 'Y')
	duration_field(mut sb, a.months, 'M')
	duration_field(mut sb, a.weeks, 'W')
	duration_field(mut sb, a.days, 'D')
	if a.has_time() {
		sb.write_u8(`T`)
		duration_field(mut sb, a.hours, 'H')
		duration_field(mut sb, a.minutes, 'M')
		mut secs := u64(0)
		mut frac := u64(0)
		for part in [
			[d.seconds, i64(1), i64(0)]!,
			[d.milliseconds, i64(1_000), i64(1_000_000)]!,
			[d.microseconds, i64(1_000_000), i64(1_000)]!,
			[d.nanoseconds, i64(1_000_000_000), i64(1)]!,
		]! {
			v := part[0]
			if v == 0 {
				continue
			}
			// The minimum i64 magnitude fits in u64, but cannot be negated as i64.
			mag := if v < 0 { u64(-(v + 1)) + 1 } else { u64(v) }
			div := u64(part[1])
			secs += mag / div
			frac += (mag % div) * u64(part[2])
		}
		secs += frac / 1_000_000_000
		frac %= 1_000_000_000
		if secs != 0 || frac != 0 {
			if frac == 0 {
				sb.write_string('${secs}S')
			} else {
				mut fs := '${frac:09}'
				for fs.len > 1 && fs.ends_with('0') {
					fs = fs[..fs.len - 1]
				}
				sb.write_string('${secs}.${fs}S')
			}
		}
	}
	return sb.str()
}
