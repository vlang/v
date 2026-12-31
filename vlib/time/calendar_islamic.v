module time

// Tabular Islamic (Hijri) calendar, type II leap years.
// The civil epoch is Friday 622-07-16 Julian; the astronomical epoch is
// Thursday 622-07-15 Julian.
const islamic_civil_epoch_days = i64(1948440 - 2440588)
const islamic_tbla_epoch_days = i64(1948439 - 2440588)

fn islamic_leap(year int) bool {
	return floor_mod(i64(year) * 11 + 14, 30) < 11
}

fn islamic_days_before_year(year int) i64 {
	return i64(year - 1) * 354 + floor_div(i64(3 + 11 * year), 30)
}

fn islamic_days_before_month(month int) i64 {
	return i64(29 * (month - 1) + month / 2)
}

fn islamic_month_days(year int, month int) int {
	if month % 2 == 1 {
		return 30
	}
	if month == 12 && islamic_leap(year) {
		return 30
	}
	return 29
}

fn islamic_fields(year int, month int, day int) DateFields {
	return DateFields{
		year:       year
		month:      month
		month_code: MonthCode{
			number: u8(month)
		}
		day:        day
		era:        if year >= 1 { 'ah' } else { 'bh' }
		era_year:   if year >= 1 { year } else { 1 - year }
	}
}

fn islamic_from_date(f DateFields, epoch_days i64) !i64 {
	if f.month < 1 || f.month > 12 {
		return calendar_error(.invalid_date, 'Islamic month out of range: ${f.month}')
	}
	max_day := islamic_month_days(f.year, f.month)
	if f.day < 1 || f.day > max_day {
		return calendar_error(.invalid_date, 'Islamic day out of range: ${f.day}')
	}
	return epoch_days + islamic_days_before_year(f.year) + islamic_days_before_month(f.month) + f.day - 1
}

fn islamic_to_date(days i64, epoch_days i64) DateFields {
	n := days - epoch_days
	mut year := int(floor_div(30 * n + 10646, 10631))
	for islamic_days_before_year(year) > n {
		year--
	}
	for islamic_days_before_year(year + 1) <= n {
		year++
	}
	mut doy := n - islamic_days_before_year(year)
	mut month := 1
	for month < 12 && doy >= islamic_days_before_month(month + 1) {
		month++
	}
	doy -= islamic_days_before_month(month)
	return islamic_fields(year, month, int(doy) + 1)
}

fn islamic_civil_from_date(f DateFields) !i64 {
	return islamic_from_date(f, islamic_civil_epoch_days)
}

fn islamic_civil_to_date(days i64) DateFields {
	return islamic_to_date(days, islamic_civil_epoch_days)
}

fn islamic_tbla_from_date(f DateFields) !i64 {
	return islamic_from_date(f, islamic_tbla_epoch_days)
}

fn islamic_tbla_to_date(days i64) DateFields {
	return islamic_to_date(days, islamic_tbla_epoch_days)
}

// Umm al-Qura uses a KACST table where available and falls back to the
// tabular civil calendar outside the table's range, following CLDR.
fn islamic_umalqura_from_date(f DateFields) !i64 {
	if start := umalqura_year_start(f.year) {
		if f.month < 1 || f.month > 12 {
			return calendar_error(.invalid_date, 'Umm al-Qura month out of range: ${f.month}')
		}
		max_day := umalqura_month_days(f.year, f.month) or { islamic_month_days(f.year, f.month) }
		if f.day < 1 || f.day > max_day {
			return calendar_error(.invalid_date, 'Umm al-Qura day out of range: ${f.day}')
		}
		mut day := start
		for m in 1 .. f.month {
			day += umalqura_month_days(f.year, m) or { islamic_month_days(f.year, m) }
		}
		return day + f.day - 1
	}
	return islamic_civil_from_date(f)
}

fn islamic_umalqura_to_date(days i64) DateFields {
	if f := umalqura_date_from_days(days) {
		return f
	}
	return islamic_civil_to_date(days)
}

// The astronomical rgsa variant depends on a crescent-visibility model. The
// current implementation uses the tabular civil calendar as a documented
// approximation; the conversion is still monotonic and round-trips.
fn islamic_rgsa_from_date(f DateFields) !i64 {
	return islamic_civil_from_date(f)
}

fn islamic_rgsa_to_date(days i64) DateFields {
	return islamic_civil_to_date(days)
}
