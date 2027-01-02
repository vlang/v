module time

// PlainDate is a calendar date with no time and no time zone.
// The canonical value is the ISO day number; the calendar only changes how
// that day is named and how arithmetic in months and years is performed.
pub struct PlainDate {
	iso_days i64
pub:
	calendar CalendarKind
}

// plain_date builds a date from calendar fields.
pub fn plain_date(f DateFields, calendar CalendarKind) !PlainDate {
	return PlainDate{
		iso_days: calendar.from_date(f)!
		calendar: calendar
	}
}

// plain_date_from_iso_days builds a date from days since 1970-01-01.
pub fn plain_date_from_iso_days(days i64, calendar CalendarKind) !PlainDate {
	if days < -100_000_000 || days > 100_000_000 {
		return calendar_error(.out_of_range, 'date out of range: ${days}')
	}
	return PlainDate{
		iso_days: days
		calendar: calendar
	}
}

// from_time interprets the Gregorian fields of a Time in the requested calendar.
pub fn plain_date_from_time(t Time, calendar CalendarKind) !PlainDate {
	return plain_date_from_iso_days(i64(days_from_civil(t.year, t.month, t.day)), calendar)
}

// PartialDateFields is the argument of PlainDate.with.
// A zero month field means "keep the current month", and month_code takes
// precedence over month when both are present.
pub struct PartialDateFields {
pub:
	year       ?int
	month      ?int
	month_code ?MonthCode
	day        ?int
}

// iso_days returns the days since 1970-01-01 of the ISO representation.
pub fn (d PlainDate) iso_date() DateFields {
	return iso_to_date(d.iso_days)
}

// fields returns the date in its calendar.
pub fn (d PlainDate) fields() !DateFields {
	return d.calendar.to_date(d.iso_days)
}

// year returns the calendar year.
pub fn (d PlainDate) year() !int {
	return (d.fields()!).year
}

// month returns the 1-based month position in the year.
pub fn (d PlainDate) month() !int {
	return (d.fields()!).month
}

// month_code returns the stable month code.
pub fn (d PlainDate) month_code() !MonthCode {
	return (d.fields()!).month_code
}

// day returns the day of the month.
pub fn (d PlainDate) day() !int {
	return (d.fields()!).day
}

// months_in_year returns the number of months in this date's year.
pub fn (d PlainDate) months_in_year() !int {
	return d.calendar.months_in_year((d.fields()!).year)
}

// days_in_month returns the number of days in this date's month.
pub fn (d PlainDate) days_in_month() !int {
	return d.calendar.days_in_month(d.fields()!)
}

// days_in_year returns the number of days in this date's year.
pub fn (d PlainDate) days_in_year() !int {
	return d.calendar.days_in_year((d.fields()!).year)
}

// in_leap_year reports whether this date is in a leap year.
pub fn (d PlainDate) in_leap_year() !bool {
	return d.calendar.in_leap_year((d.fields()!).year)
}

// day_of_week returns the ISO weekday (Monday = 1 ... Sunday = 7).
pub fn (d PlainDate) day_of_week() int {
	iso := d.iso_date()
	return day_of_week(iso.year, iso.month, iso.day)
}

// day_of_year returns the 1-based day of the year in this calendar.
pub fn (d PlainDate) day_of_year() !int {
	f := d.fields()!
	start := d.calendar.from_date(DateFields{
		year:  f.year
		month: 1
		day:   1
	})!
	return int(d.iso_days - start) + 1
}

// with returns a copy with selected fields replaced.
pub fn (d PlainDate) with(partial PartialDateFields, overflow Overflow) !PlainDate {
	f := d.fields()!
	mut y := f.year
	mut m := f.month
	mut mc := f.month_code
	mut day := f.day
	if v := partial.year {
		y = v
	}
	if v := partial.month {
		m = v
		mc = MonthCode{}
	}
	if v := partial.month_code {
		mc = v
		m = 0
	}
	if v := partial.day {
		day = v
	}
	if m == 0 {
		m = d.calendar.month_from_code(y, mc) or {
			months := d.calendar.months_in_year(y)
			if months == 0 {
				1
			} else {
				if mc.leap { months } else { int(mc.number) }
			}
		}
	}
	months := d.calendar.months_in_year(y)
	if months > 0 && m > months {
		if overflow == .reject {
			return calendar_error(.invalid_date, 'month ${m} does not exist in year ${y}')
		}
		m = months
	}
	max_day := d.calendar.days_in_month(DateFields{
		year:  y
		month: m
		day:   1
	}) or {
		if overflow == .reject {
			return calendar_error(.invalid_date, 'month ${m} does not exist in year ${y}')
		}
		day
	}
	if day > max_day {
		if overflow == .reject {
			return calendar_error(.invalid_date, 'day ${day} does not exist in month ${m} of ${y}')
		}
		day = max_day
	}
	return plain_date(DateFields{
		year:  y
		month: m
		day:   day
	}, d.calendar)
}

// with_calendar keeps the same day and changes how it is named.
pub fn (d PlainDate) with_calendar(calendar CalendarKind) PlainDate {
	return PlainDate{
		iso_days: d.iso_days
		calendar: calendar
	}
}

// add moves the date by calendar years, months, weeks and days.
// Time units smaller than a day are rejected: use PlainDateTime for those.
pub fn (d PlainDate) add(delta CalendarDuration) !PlainDate {
	if delta.has_time() {
		return calendar_error(.invalid_date, 'PlainDate.add does not accept time units')
	}
	f := d.fields()!
	mut y := f.year + int(delta.years)
	mut m := f.month + int(delta.months)
	for {
		months := d.calendar.months_in_year(y)
		if months == 0 {
			break
		}
		if m > months {
			m -= months
			y++
			continue
		}
		break
	}
	for m < 1 {
		y--
		months := d.calendar.months_in_year(y)
		if months == 0 {
			break
		}
		m += months
	}
	max_day := d.calendar.days_in_month(DateFields{
		year:  y
		month: m
		day:   1
	}) or { f.day }
	day := if f.day > max_day { max_day } else { f.day }
	base := d.calendar.from_date(DateFields{
		year:  y
		month: m
		day:   day
	})!
	return plain_date_from_iso_days(base + delta.weeks * 7 + delta.days, d.calendar)
}

// subtract moves the date backwards.
pub fn (d PlainDate) subtract(delta CalendarDuration) !PlainDate {
	return d.add(delta.negated())
}

// until returns the calendar distance to other, balanced down to largest.
pub fn (d PlainDate) until(other PlainDate, largest DateUnit) !CalendarDuration {
	if largest == .day {
		return CalendarDuration{
			days: other.iso_days - d.iso_days
		}
	}
	if largest == .week {
		total := other.iso_days - d.iso_days
		return CalendarDuration{
			weeks: total / 7
			days:  total % 7
		}
	}
	sign := if other.iso_days >= d.iso_days { i64(1) } else { i64(-1) }
	start := if sign > 0 { d } else { other }
	end := if sign > 0 { other } else { d }
	if start.iso_days == end.iso_days {
		return CalendarDuration{}
	}
	sf := start.fields()!
	ef := end.fields()!
	mut years := if largest == .year { i64(ef.year - sf.year) } else { i64(0) }
	if years < 0 {
		years = 0
	}
	for years > 0 {
		candidate := start.add(CalendarDuration{
			years: years
		}) or { break }
		if candidate.iso_days <= end.iso_days {
			break
		}
		years--
	}
	// Counting months from zero would make the work quadratic in the span, because
	// every add walks all the years again. Start at the month that contains end.
	mut months := if largest == .month { start.months_to_month_of(end)! } else { i64(0) }
	for months > 0 {
		candidate := start.add(CalendarDuration{
			months: months
		}) or {
			months--
			continue
		}
		if candidate.iso_days <= end.iso_days {
			break
		}
		months--
	}
	mut cursor := start.add(CalendarDuration{
		years:  years
		months: months
	})!
	for {
		// Apply both units from start, as add does. The year step alone
		// may have constrained February 29 to February 28.
		next := start.add(CalendarDuration{
			years:  years
			months: months + 1
		}) or { break }
		if next.iso_days > end.iso_days {
			break
		}
		months++
		cursor = next
	}
	days := end.iso_days - cursor.iso_days
	return CalendarDuration{
		years:  years * sign
		months: months * sign
		days:   days * sign
	}
}

// months_to_month_of returns the number of month steps from the month of d to the
// month that contains end, both in the calendar of d. d must not be after end.
// Year lengths are summed, since some calendars have years with 13 months.
// It returns an error when the calendar of d cannot represent the whole span.
fn (d PlainDate) months_to_month_of(end PlainDate) !i64 {
	sf := d.fields()!
	ef := d.calendar.to_date(end.iso_days)!
	mut months := i64(ef.month - sf.month)
	for year in sf.year .. ef.year {
		in_year := d.calendar.months_in_year(year)
		if in_year == 0 {
			return calendar_error(.out_of_range, '${d.calendar.id()} year out of range: ${year}')
		}
		months += in_year
	}
	return months
}

// equals compares both the day and the calendar, like Temporal.
pub fn (d PlainDate) equals(other PlainDate) bool {
	return d.iso_days == other.iso_days && d.calendar == other.calendar
}

// compare orders by the ISO day number, ignoring the calendar.
pub fn (d PlainDate) compare(other PlainDate) int {
	if d.iso_days < other.iso_days {
		return -1
	}
	if d.iso_days > other.iso_days {
		return 1
	}
	return 0
}

// == compares day and calendar.
pub fn (d PlainDate) == (other PlainDate) bool {
	return d.equals(other)
}

// < compares the ISO day number.
pub fn (d PlainDate) < (other PlainDate) bool {
	return d.iso_days < other.iso_days
}

// to_time returns midnight of this date as a Gregorian time.Time.
pub fn (d PlainDate) to_time() !Time {
	f := d.iso_date()
	return new(Time{
		year:  f.year
		month: f.month
		day:   f.day
	})
}

// to_string returns the RFC 9557 representation: ISO date plus [u-ca=...].
pub fn (d PlainDate) to_string() string {
	iso := d.iso_date()
	mut s := format_iso_date(iso.year, iso.month, iso.day)
	if d.calendar != .iso8601 {
		s += '[u-ca=${d.calendar.id()}]'
	}
	return s
}

// str is an alias for to_string.
pub fn (d PlainDate) str() string {
	return d.to_string()
}

fn format_iso_date(year int, month int, day int) string {
	return '${format_iso_year(year)}-${month:02}-${day:02}'
}

fn format_iso_year(year int) string {
	if year >= 0 && year <= 9999 {
		return '${year:04}'
	}
	if year < 0 {
		return '-${-year:06}'
	}
	return '+${year:06}'
}
