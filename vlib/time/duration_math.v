module time

// has_calendar_date_units reports whether a duration has units whose length
// depends on a date: years, months or weeks.
fn has_calendar_date_units(d CalendarDuration) bool {
	return d.years != 0 || d.months != 0 || d.weeks != 0
}

// calendar_unit_duration wraps a count of one calendar unit.
fn calendar_unit_duration(unit DateUnit, count i64) CalendarDuration {
	return match unit {
		.year { CalendarDuration{ years: count } }
		.month { CalendarDuration{ months: count } }
		.week { CalendarDuration{ weeks: count } }
		.day { CalendarDuration{ days: count } }
	}
}

// calendar_duration_from_nanoseconds splits an exact nanosecond count into
// days and clock fields. Division truncates towards zero, so all fields keep
// the sign of the input and stay consistent with each other.
fn calendar_duration_from_nanoseconds(nanos i64) CalendarDuration {
	days := nanos / nanos_per_day
	mut rest := nanos - days * nanos_per_day
	hours := rest / hour
	rest -= hours * hour
	minutes := rest / minute
	rest -= minutes * minute
	seconds := rest / second
	rest -= seconds * second
	milliseconds := rest / millisecond
	rest -= milliseconds * millisecond
	microseconds := rest / microsecond
	rest -= microseconds * microsecond
	return CalendarDuration{
		days:         days
		hours:        hours
		minutes:      minutes
		seconds:      seconds
		milliseconds: milliseconds
		microseconds: microseconds
		nanoseconds:  rest
	}
}

// exact_duration_parts splits a duration without calendar units into whole
// days and a remainder smaller than a day. The split truncates, so the pair
// always represents the same instant and the remainder keeps the sign of the
// time part.
fn exact_duration_parts(d CalendarDuration) (i64, i64) {
	t := i64(d.time_part())
	return d.days + t / nanos_per_day, t % nanos_per_day
}

// round_signed_nanoseconds rounds a signed nanosecond count. Directed modes
// and ties are applied to the magnitude and the sign is restored, so ceil and
// floor keep their mathematical meaning for negative durations.
fn round_signed_nanoseconds(value i64, unit TimeUnit, increment int, mode RoundingMode) !i64 {
	scale := time_unit_nanoseconds(unit)
	count := i64(if increment < 1 { 1 } else { increment })
	if count > max_i64 / scale {
		return calendar_error(.out_of_range, 'rounding step does not fit in i64 nanoseconds')
	}
	step := scale * count
	magnitude := if value < 0 { -value } else { value }
	q := magnitude / step
	r := magnitude % step
	if r == 0 {
		return value
	}
	magnitude_mode := if value >= 0 {
		mode
	} else {
		match mode {
			.ceil { RoundingMode.floor }
			.floor { RoundingMode.ceil }
			else { mode }
		}
	}
	mut rounded := magnitude - r
	if round_towards_upper_multiple(magnitude, q, r, step, magnitude_mode) {
		if rounded > max_i64 - step {
			return calendar_error(.out_of_range, 'rounded duration does not fit in i64 nanoseconds')
		}
		rounded += step
	}
	return if value < 0 { -rounded } else { rounded }
}

// round rounds the days and clock fields to opts.smallest_unit times
// opts.increment using opts.rounding_mode. Days and clock fields are rounded
// together, so an increment that does not divide a day still lands on the
// nearest multiple of the increment.
// Years, months and weeks are preserved, because rounding a clock unit never
// renames them; relative_to is required when they are present, since those
// units have no fixed length, and it is checked as a valid starting date for
// the calendar fields. The rounding keeps the sign of the duration.
pub fn (d CalendarDuration) round(opts RoundOptions, relative_to ?PlainDate) !CalendarDuration {
	if has_calendar_date_units(d) {
		rel := relative_to or {
			return calendar_error(.invalid_date, 'CalendarDuration.round requires relative_to when years, months or weeks are present')
		}
		_ = rel.add(CalendarDuration{
			years:  d.years
			months: d.months
			weeks:  d.weeks
			days:   d.days
		})!
	}
	// Rounding uses the absolute magnitude, so even the negative limit must fit when negated.
	values := [d.days, d.hours, d.minutes, d.seconds, d.milliseconds, d.microseconds, d.nanoseconds]!
	scales := [nanos_per_day, i64(hour), i64(minute), i64(second), i64(millisecond), i64(microsecond),
		i64(1)]!
	mut total := i64(0)
	for i, value in values {
		scale := scales[i]
		if value > max_i64 / scale || value < -max_i64 / scale {
			return calendar_error(.out_of_range, 'duration does not fit in i64 nanoseconds')
		}
		part := value * scale
		if (part > 0 && total > max_i64 - part) || (part < 0 && total < -max_i64 - part) {
			return calendar_error(.out_of_range, 'duration does not fit in i64 nanoseconds')
		}
		total += part
	}
	rounded := round_signed_nanoseconds(total, opts.smallest_unit, opts.increment, opts.rounding_mode)!
	clock := calendar_duration_from_nanoseconds(rounded)
	return CalendarDuration{
		years:        d.years
		months:       d.months
		weeks:        d.weeks
		days:         clock.days
		hours:        clock.hours
		minutes:      clock.minutes
		seconds:      clock.seconds
		milliseconds: clock.milliseconds
		microseconds: clock.microseconds
		nanoseconds:  clock.nanoseconds
	}
}

// whole_calendar_units counts how many whole units fit between a and b.
// a must not be after b. The estimate from until() is corrected one unit at a
// time, so the count stays right when month or year lengths vary.
fn whole_calendar_units(a PlainDateTime, b PlainDateTime, unit DateUnit) !i64 {
	diff := a.until(b, unit)!
	mut whole := if unit == .year { diff.years } else { diff.years * 12 + diff.months }
	mut base := a.date.add(calendar_unit_duration(unit, whole))!
	for plain_date_time(base, a.time).compare(b) > 0 {
		whole--
		base = a.date.add(calendar_unit_duration(unit, whole))!
	}
	mut next := base.add(calendar_unit_duration(unit, 1))!
	for plain_date_time(next, a.time).compare(b) <= 0 {
		whole++
		base = next
		next = base.add(calendar_unit_duration(unit, 1))!
	}
	return whole
}

// duration_total_between expresses the distance from start to end in unit.
// Month and year totals are the whole units plus the fraction of the next
// unit, measured from the last whole-unit boundary.
fn duration_total_between(start PlainDateTime, end PlainDateTime, unit DateUnit) !f64 {
	c := end.compare(start)
	if c == 0 {
		return 0.0
	}
	sign := if c > 0 { 1.0 } else { -1.0 }
	a := if c > 0 { start } else { end }
	b := if c > 0 { end } else { start }
	if unit == .day || unit == .week {
		mut days := b.date.iso_days - a.date.iso_days
		mut rem := b.time.nanoseconds() - a.time.nanoseconds()
		if rem < 0 {
			days--
			rem += nanos_per_day
		}
		if unit == .week {
			return sign * (f64(days) / 7.0 + f64(rem) / f64(7 * nanos_per_day))
		}
		return sign * (f64(days) + f64(rem) / f64(nanos_per_day))
	}
	whole := whole_calendar_units(a, b, unit)!
	base := a.date.add(calendar_unit_duration(unit, whole))!
	next := base.add(calendar_unit_duration(unit, 1))!
	denom := (next.iso_days - base.iso_days) * nanos_per_day
	date_remainder := (b.date.iso_days - base.iso_days) * nanos_per_day
	remainder := date_remainder + b.time.nanoseconds() - a.time.nanoseconds()
	return sign * (f64(whole) + f64(remainder) / f64(denom))
}

// total returns the length of the duration in unit as a fractional number.
// Years, months and weeks require relative_to because their length depends on
// the date; weeks count as calendar units for consistency even though they are
// always seven days. Days and clock units are exact, and clock units use the
// exact time part. Totals in months or years also require relative_to, since
// days cannot be converted to them without a date.
pub fn (d CalendarDuration) total(unit DateUnit, relative_to ?PlainDate) !f64 {
	if d.is_zero() {
		return 0.0
	}
	if has_calendar_date_units(d) && relative_to == none {
		return calendar_error(.invalid_date, 'CalendarDuration.total requires relative_to when years, months or weeks are present')
	}
	if (unit == .year || unit == .month) && relative_to == none {
		return calendar_error(.invalid_date, 'CalendarDuration.total in months or years requires relative_to')
	}
	rel := relative_to or {
		q, r := exact_duration_parts(d)
		if unit == .week {
			return f64(q) / 7.0 + f64(r) / f64(7 * nanos_per_day)
		}
		return f64(q) + f64(r) / f64(nanos_per_day)
	}
	start := plain_date_time(rel, PlainTime{})
	end := start.add(d)!
	return duration_total_between(start, end, unit)!
}

// balance rewrites the duration so that no unit is larger than largest.
// Years and months are resolved against relative_to, and weeks are treated as
// calendar units there. When largest is month or year, the remainder is kept
// in the smaller calendar units and in the clock fields.
pub fn (d CalendarDuration) balance(largest DateUnit, relative_to ?PlainDate) !CalendarDuration {
	if d.is_zero() {
		return CalendarDuration{}
	}
	if has_calendar_date_units(d) && relative_to == none {
		return calendar_error(.invalid_date, 'CalendarDuration.balance requires relative_to when years, months or weeks are present')
	}
	if (largest == .month || largest == .year) && relative_to == none {
		return calendar_error(.invalid_date, 'CalendarDuration.balance to months or years requires relative_to')
	}
	if largest == .day || largest == .week {
		mut days := d.days
		if rel := relative_to {
			days = rel.add(CalendarDuration{
				years:  d.years
				months: d.months
				weeks:  d.weeks
				days:   d.days
			})!.iso_days - rel.iso_days
		}
		flat := CalendarDuration{
			days:         days
			hours:        d.hours
			minutes:      d.minutes
			seconds:      d.seconds
			milliseconds: d.milliseconds
			microseconds: d.microseconds
			nanoseconds:  d.nanoseconds
		}
		whole_days, rem := exact_duration_parts(flat)
		clock := calendar_duration_from_nanoseconds(rem)
		if largest == .week {
			return CalendarDuration{
				weeks:        whole_days / 7
				days:         whole_days % 7
				hours:        clock.hours
				minutes:      clock.minutes
				seconds:      clock.seconds
				milliseconds: clock.milliseconds
				microseconds: clock.microseconds
				nanoseconds:  clock.nanoseconds
			}
		}
		return CalendarDuration{
			days:         whole_days
			hours:        clock.hours
			minutes:      clock.minutes
			seconds:      clock.seconds
			milliseconds: clock.milliseconds
			microseconds: clock.microseconds
			nanoseconds:  clock.nanoseconds
		}
	}
	rel := relative_to or {
		return calendar_error(.invalid_date, 'CalendarDuration.balance requires relative_to')
	}
	start := plain_date_time(rel, PlainTime{})
	end := start.add(d)!
	c := end.compare(start)
	if c == 0 {
		return CalendarDuration{}
	}
	a := if c > 0 { start } else { end }
	b := if c > 0 { end } else { start }
	whole := whole_calendar_units(a, b, largest)!
	mut lead := calendar_unit_duration(largest, whole)
	mut base := a.date.add(lead)!
	if largest == .year {
		months := whole_calendar_units(plain_date_time(base, a.time), b, .month)!
		lead = lead.add(CalendarDuration{
			months: months
		})
		base = base.add(CalendarDuration{
			months: months
		})!
	}
	mut rem_days := b.date.iso_days - base.iso_days
	mut rem_time := b.time.nanoseconds() - a.time.nanoseconds()
	if rem_time < 0 {
		rem_days--
		rem_time += nanos_per_day
	}
	clock := calendar_duration_from_nanoseconds(rem_days * nanos_per_day + rem_time)
	res := lead.add(clock)
	return if c > 0 { res } else { res.negated() }
}

// compare orders two durations by the instants they reach from relative_to.
// relative_to is required when either duration has years, months or weeks;
// otherwise days and clock fields are compared exactly.
pub fn (d CalendarDuration) compare(other CalendarDuration, relative_to ?PlainDate) !int {
	if !has_calendar_date_units(d) && !has_calendar_date_units(other) {
		a_days, a_rem := exact_duration_parts(d)
		b_days, b_rem := exact_duration_parts(other)
		if a_days != b_days {
			return if a_days < b_days { -1 } else { 1 }
		}
		if a_rem != b_rem {
			return if a_rem < b_rem { -1 } else { 1 }
		}
		return 0
	}
	rel := relative_to or {
		return calendar_error(.invalid_date, 'CalendarDuration.compare requires relative_to when years, months or weeks are present')
	}
	start := plain_date_time(rel, PlainTime{})
	a := start.add(d)!
	b := start.add(other)!
	return a.compare(b)
}
