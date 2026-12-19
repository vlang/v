module time

// ISO 8601 calendar: proleptic Gregorian dates without eras.
fn iso_from_date(f DateFields) !i64 {
	if f.month < 1 || f.month > 12 {
		return calendar_error(.invalid_date, 'ISO month out of range: ${f.month}')
	}
	max_day := days_in_month(f.month, f.year)!
	if f.day < 1 || f.day > max_day {
		return calendar_error(.invalid_date, 'ISO day out of range: ${f.day}')
	}
	return i64(days_from_civil(f.year, f.month, f.day))
}

fn iso_to_date(days i64) DateFields {
	y, m, d := civil_from_days(days)
	return DateFields{
		year:       y
		month:      m
		month_code: MonthCode{
			number: u8(m)
		}
		day:        d
	}
}

// Gregorian calendar: the ISO days with the CE/BCE era pair.
fn gregory_from_date(f DateFields) !i64 {
	return iso_from_date(f)
}

fn gregory_to_date(days i64) DateFields {
	f := iso_to_date(days)
	y := f.year
	return DateFields{
		...f
		era:      if y >= 1 { 'ce' } else { 'bce' }
		era_year: if y >= 1 { y } else { 1 - y }
	}
}

// julian_days_in_month returns the length of a month in the proleptic Julian calendar.
fn julian_days_in_month(year int, month int) int {
	if month == 2 {
		return if floor_mod(i64(year), 4) == 0 { 29 } else { 28 }
	}
	return month_days[month - 1]
}

// julian_to_jdn converts a proleptic Julian date to a Julian day number.
fn julian_to_jdn(year int, month int, day int) i64 {
	a := floor_div(i64(14 - month), 12)
	y := i64(year) + 4800 - a
	m := i64(month) + 12 * a - 3
	return i64(day) + floor_div(153 * m + 2, 5) + 365 * y + floor_div(y, 4) - 32083
}

fn julian_from_date(f DateFields) !i64 {
	if f.month < 1 || f.month > 12 {
		return calendar_error(.invalid_date, 'Julian month out of range: ${f.month}')
	}
	max_day := julian_days_in_month(f.year, f.month)
	if f.day < 1 || f.day > max_day {
		return calendar_error(.invalid_date, 'Julian day out of range: ${f.day}')
	}
	return epoch_days_from_jdn(julian_to_jdn(f.year, f.month, f.day))
}

fn julian_to_date(days i64) DateFields {
	jdn := jdn_from_epoch_days(days)
	c := jdn + 32082
	d := floor_div(4 * c + 3, 1461)
	e := c - floor_div(1461 * d, 4)
	m := floor_div(5 * e + 2, 153)
	day := int(e - floor_div(153 * m + 2, 5) + 1)
	month := int(m + 3 - 12 * floor_div(m, 10))
	year := int(d - 4800 + floor_div(m, 10))
	return DateFields{
		year:       year
		month:      month
		month_code: MonthCode{
			number: u8(month)
		}
		day:        day
		era:        if year >= 1 { 'ce' } else { 'bce' }
		era_year:   if year >= 1 { year } else { 1 - year }
	}
}
