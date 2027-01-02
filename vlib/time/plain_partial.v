module time

// PlainYearMonth is a year and a month in a calendar, without a day.
// `reference` is the ISO day of the first day of that calendar month.
pub struct PlainYearMonth {
	reference i64
pub:
	calendar CalendarKind
}

// plain_year_month builds a year-month from calendar fields.
pub fn plain_year_month(f DateFields, calendar CalendarKind) !PlainYearMonth {
	first := plain_date(DateFields{
		...f
		day: 1
	}, calendar)!
	return PlainYearMonth{
		reference: first.iso_days
		calendar:  calendar
	}
}

// fields returns the year, month and month code.
pub fn (ym PlainYearMonth) fields() !DateFields {
	return ym.calendar.to_date(ym.reference)
}

// year returns the calendar year.
pub fn (ym PlainYearMonth) year() !int {
	return (ym.fields()!).year
}

// month returns the month position in the year.
pub fn (ym PlainYearMonth) month() !int {
	return (ym.fields()!).month
}

// month_code returns the stable month code.
pub fn (ym PlainYearMonth) month_code() !MonthCode {
	return (ym.fields()!).month_code
}

// months_in_year returns the number of months in this year.
pub fn (ym PlainYearMonth) months_in_year() !int {
	return ym.calendar.months_in_year((ym.fields()!).year)
}

// days_in_year returns the number of days in this year.
pub fn (ym PlainYearMonth) days_in_year() !int {
	return ym.calendar.days_in_year((ym.fields()!).year)
}

// days_in_month returns the number of days in this month.
pub fn (ym PlainYearMonth) days_in_month() !int {
	return ym.calendar.days_in_month(ym.fields()!)
}

// to_plain_date combines the year-month with a day.
pub fn (ym PlainYearMonth) to_plain_date(day int) !PlainDate {
	return plain_date(DateFields{
		...(ym.fields()!)
		day: day
	}, ym.calendar)
}

// add moves by years and months. Other units are ignored, as in Temporal.
pub fn (ym PlainYearMonth) add(delta CalendarDuration) !PlainYearMonth {
	first := ym.to_plain_date(1)!
	d := first.add(CalendarDuration{
		years:  delta.years
		months: delta.months
	})!
	return plain_year_month(DateFields{
		...(d.fields()!)
		day: 1
	}, ym.calendar)
}

// until returns the distance in years and months.
pub fn (ym PlainYearMonth) until(other PlainYearMonth, largest DateUnit) !CalendarDuration {
	a := ym.to_plain_date(1)!
	b := other.to_plain_date(1)!
	diff := a.until(b, if largest == .year { DateUnit.year } else { DateUnit.month })!
	return CalendarDuration{
		years:  diff.years
		months: diff.months
	}
}

// equals compares year, month and calendar.
pub fn (ym PlainYearMonth) equals(other PlainYearMonth) bool {
	return ym.reference == other.reference && ym.calendar == other.calendar
}

// compare orders by the ISO reference day.
pub fn (ym PlainYearMonth) compare(other PlainYearMonth) int {
	if ym.reference < other.reference {
		return -1
	}
	if ym.reference > other.reference {
		return 1
	}
	return 0
}

// == compares year, month and calendar.
pub fn (ym PlainYearMonth) == (other PlainYearMonth) bool {
	return ym.equals(other)
}

// to_string returns the ISO reference year-month with a calendar annotation.
pub fn (ym PlainYearMonth) to_string() string {
	iso := iso_to_date(ym.reference)
	mut s := '${format_iso_year(iso.year)}-${iso.month:02}'
	if ym.calendar != .iso8601 {
		s += '[u-ca=${ym.calendar.id()}]'
	}
	return s
}

// str is an alias for to_string.
pub fn (ym PlainYearMonth) str() string {
	return ym.to_string()
}

// PlainMonthDay is a month and a day in a calendar, without a year.
// `reference` is an ISO day used to resolve the calendar fields.
pub struct PlainMonthDay {
	reference i64
pub:
	calendar CalendarKind
}

// plain_month_day builds a month-day from calendar fields.
// A zero year asks the constructor to find a year where the fields exist.
pub fn plain_month_day(f DateFields, calendar CalendarKind) !PlainMonthDay {
	if f.year != 0 {
		d := plain_date(f, calendar)!
		return PlainMonthDay{
			reference: d.iso_days
			calendar:  calendar
		}
	}
	for year in 1970 .. 2100 {
		if d := plain_date(DateFields{
			...f
			year: year
		}, calendar) {
			return PlainMonthDay{
				reference: d.iso_days
				calendar:  calendar
			}
		}
	}
	return calendar_error(.invalid_date, 'cannot resolve month/day ${f.month}/${f.day}')
}

// fields returns the month, month code and day.
pub fn (md PlainMonthDay) fields() !DateFields {
	return md.calendar.to_date(md.reference)
}

// month_code returns the stable month code.
pub fn (md PlainMonthDay) month_code() !MonthCode {
	return (md.fields()!).month_code
}

// day returns the day of the month.
pub fn (md PlainMonthDay) day() !int {
	return (md.fields()!).day
}

// to_plain_date resolves the month-day in a given year.
pub fn (md PlainMonthDay) to_plain_date(year int, overflow Overflow) !PlainDate {
	f := md.fields()!
	mut attempt := f.day
	for attempt >= 1 {
		if d := plain_date(DateFields{
			year:       year
			month_code: f.month_code
			day:        attempt
		}, md.calendar) {
			return d
		}
		if overflow == .reject {
			break
		}
		attempt--
	}
	return calendar_error(.invalid_date, 'month code ${f.month_code.str()} does not exist in ${year}')
}

// equals compares month, day and calendar.
pub fn (md PlainMonthDay) equals(other PlainMonthDay) bool {
	return md.calendar == other.calendar && md.compare(other) == 0
}

// compare orders by calendar ID, stable month code and day, ignoring the reference year.
pub fn (md PlainMonthDay) compare(other PlainMonthDay) int {
	if md.calendar != other.calendar {
		return if md.calendar.id() < other.calendar.id() { -1 } else { 1 }
	}
	if a := md.fields() {
		if b := other.fields() {
			if a.month_code.number != b.month_code.number {
				return if a.month_code.number < b.month_code.number { -1 } else { 1 }
			}
			if a.month_code.leap != b.month_code.leap {
				return if a.month_code.leap { 1 } else { -1 }
			}
			if a.day == b.day {
				return 0
			}
			return if a.day < b.day { -1 } else { 1 }
		}
	}
	if md.reference < other.reference {
		return -1
	}
	if md.reference > other.reference {
		return 1
	}
	return 0
}

// == compares month, day and calendar.
pub fn (md PlainMonthDay) == (other PlainMonthDay) bool {
	return md.equals(other)
}

// to_string returns the ISO reference month-day with a calendar annotation.
pub fn (md PlainMonthDay) to_string() string {
	iso := iso_to_date(md.reference)
	mut s := '${iso.month:02}-${iso.day:02}'
	if md.calendar != .iso8601 {
		s += '[u-ca=${md.calendar.id()}]'
	}
	return s
}

// str is an alias for to_string.
pub fn (md PlainMonthDay) str() string {
	return md.to_string()
}
