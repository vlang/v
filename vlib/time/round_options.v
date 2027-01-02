module time

// TimeUnit is a clock unit smaller than or equal to an hour.
pub enum TimeUnit {
	hour
	minute
	second
	millisecond
	microsecond
	nanosecond
}

// RoundingMode controls how a value between two units is rounded.
// Half modes choose the nearest multiple. Odd nanosecond steps never tie.
pub enum RoundingMode {
	half_expand
	half_trunc
	half_even
	ceil
	floor
	trunc
	expand
}

// RoundOptions selects the smallest unit, the increment and the rounding mode.
pub struct RoundOptions {
pub:
	smallest_unit TimeUnit     = .nanosecond
	rounding_mode RoundingMode = .half_expand
	increment     int          = 1
}

// PartialTimeFields is a bag of optional clock fields for `with`.
pub struct PartialTimeFields {
pub:
	hour       ?int
	minute     ?int
	second     ?int
	nanosecond ?int
}

// PartialDateTimeFields is a bag of optional date and time fields for `with`.
pub struct PartialDateTimeFields {
pub:
	year       ?int
	month      ?int
	month_code ?MonthCode
	day        ?int
	hour       ?int
	minute     ?int
	second     ?int
	nanosecond ?int
}

// time_unit_nanoseconds returns the length of a clock unit.
pub fn time_unit_nanoseconds(unit TimeUnit) i64 {
	return match unit {
		.hour { hour }
		.minute { minute }
		.second { second }
		.millisecond { millisecond }
		.microsecond { microsecond }
		.nanosecond { 1 }
	}
}

// round_nanoseconds rounds `value` to a multiple of unit * increment.
fn round_nanoseconds(value i64, unit TimeUnit, increment int, mode RoundingMode) i64 {
	step := time_unit_nanoseconds(unit) * i64(if increment < 1 { 1 } else { increment })
	if step <= 1 {
		return value
	}
	q := floor_div(value, step)
	r := value - q * step
	if r == 0 {
		return value
	}
	down := q * step
	return if round_towards_upper_multiple(value, q, r, step, mode) { (q + 1) * step } else { down }
}

// round_towards_upper_multiple decides between adjacent multiples for a nonzero remainder.
fn round_towards_upper_multiple(value i64, q i64, r i64, step i64, mode RoundingMode) bool {
	distance_up := step - r
	return match mode {
		.ceil { true }
		.floor { false }
		.trunc { value < 0 }
		.expand { value >= 0 }
		.half_expand { r > distance_up || (r == distance_up && value >= 0) }
		.half_trunc { r > distance_up || (r == distance_up && value < 0) }
		.half_even { r > distance_up || (r == distance_up && q % 2 != 0) }
	}
}

// with returns a copy of the time with selected fields replaced.
pub fn (t PlainTime) with(partial PartialTimeFields) !PlainTime {
	h := partial.hour or { t.hour() }
	mi := partial.minute or { t.minute() }
	s := partial.second or { t.second() }
	ns := partial.nanosecond or { t.nanosecond() }
	return plain_time(h, mi, s, ns)
}

// round rounds the time of day to the requested unit.
// A result of exactly 24:00 wraps to 00:00.
pub fn (t PlainTime) round(opts RoundOptions) !PlainTime {
	n := round_nanoseconds(t.nanoseconds(), opts.smallest_unit, opts.increment,
		opts.rounding_mode)
	return plain_time_from_nanoseconds(floor_mod(n, nanos_per_day))
}

// start_of_day returns the first instant of the date in the given zone.
pub fn (dt PlainDateTime) start_of_day() PlainDateTime {
	return plain_date_time(dt.date, PlainTime{})
}

// end_of_day returns the last nanosecond of the date.
pub fn (dt PlainDateTime) end_of_day() PlainDateTime {
	return plain_date_time(dt.date, PlainTime{
		nanos: nanos_per_day - 1
	})
}

// with returns a copy of the date-time with selected fields replaced.
pub fn (dt PlainDateTime) with(partial PartialDateTimeFields) !PlainDateTime {
	date_partial := PartialDateFields{
		year:       partial.year
		month:      partial.month
		month_code: partial.month_code
		day:        partial.day
	}
	date := dt.date.with(date_partial, .constrain)!
	tm := dt.time.with(PartialTimeFields{
		hour:       partial.hour
		minute:     partial.minute
		second:     partial.second
		nanosecond: partial.nanosecond
	})!
	return plain_date_time(date, tm)
}

// round rounds the time part, carrying a full day into the date.
pub fn (dt PlainDateTime) round(opts RoundOptions) !PlainDateTime {
	total := dt.time.nanoseconds()
	rounded := round_nanoseconds(total, opts.smallest_unit, opts.increment,
		opts.rounding_mode)
	carry := floor_div(rounded, nanos_per_day)
	tm := plain_time_from_nanoseconds(floor_mod(rounded, nanos_per_day))!
	date := dt.date.add(CalendarDuration{
		days: carry
	})!
	return plain_date_time(date, tm)
}

// to_plain_date returns the date part.
pub fn (dt PlainDateTime) to_plain_date() PlainDate {
	return dt.date
}

// to_plain_time returns the time part.
pub fn (dt PlainDateTime) to_plain_time() PlainTime {
	return dt.time
}

// to_zoned_date_time resolves the wall-clock date-time in a zone.
pub fn (dt PlainDateTime) to_zoned_date_time(loc &Location, disambiguation Disambiguation) !ZonedDateTime {
	return zoned_date_time_from_plain(dt, loc, disambiguation)
}
