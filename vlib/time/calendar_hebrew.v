module time

// The arithmetic Hebrew calendar is lunisolar: a 19-year Metonic cycle holds
// 235 lunar months, 12 common years of 12 months and 7 leap years of 13.
// Months are numbered from Tishrei, the civil new year. Postponement rules
// make a common year 353, 354 or 355 days and a leap year 383, 384 or 385.

// hebrew_epoch_jdn is the Julian day number of 1 Tishrei AM 1
// (Monday, 7 October 3761 BCE in the proleptic Julian calendar).
const hebrew_epoch_jdn = i64(347998)

// hebrew_is_leap reports whether a year has the extra month of Adar I.
fn hebrew_is_leap(year int) bool {
	return floor_mod(i64(year) * 7 + 1, 19) < 7
}

// hebrew_months_elapsed counts the lunations from the Hebrew epoch to Tishrei
// of `year`.
fn hebrew_months_elapsed(year int) i64 {
	cycles := floor_div(i64(year) - 1, 19)
	cycle_year := floor_mod(i64(year) - 1, 19)
	return 235 * cycles + 12 * cycle_year + floor_div(7 * cycle_year + 1, 19)
}

// hebrew_elapsed_days returns the day number of Rosh Hashanah of `year`,
// counted from the Hebrew epoch as day 1, after the molad of Tishrei and the
// four postponement rules (dehiyyot).
fn hebrew_elapsed_days(year int) i64 {
	months := hebrew_months_elapsed(year)
	// One lunation is 29 days, 12 hours and 793 parts (1080 parts an hour).
	parts_elapsed := 204 + 793 * floor_mod(months, 1080)
	hours := 5 + 12 * months + 793 * floor_div(months, 1080) + floor_div(parts_elapsed, 1080)
	day := 1 + 29 * months + floor_div(hours, 24)
	parts := 1080 * floor_mod(hours, 24) + floor_mod(parts_elapsed, 1080)
	mut result := day
	// Molad zaqen: a molad at or after noon postpones Rosh Hashanah.
	// GaTaRaD and BeTuTaKPaT postpone a Tuesday or Monday molad when the
	// neighbouring year would otherwise be too long or too short.
	if parts >= 19440
		|| (floor_mod(day, 7) == 2 && parts >= 9924 && !hebrew_is_leap(year))
		|| (floor_mod(day, 7) == 1 && parts >= 16789 && hebrew_is_leap(year - 1)) {
		result++
	}
	// Lo ADU Rosh: Rosh Hashanah never falls on Sunday, Wednesday or Friday.
	dow := floor_mod(result, 7)
	if dow == 0 || dow == 3 || dow == 5 {
		result++
	}
	return result
}

// hebrew_new_year returns the Julian day number of 1 Tishrei of `year`.
fn hebrew_new_year(year int) i64 {
	return hebrew_epoch_jdn + hebrew_elapsed_days(year) - 1
}

// hebrew_year_days returns the length of a Hebrew year in days.
fn hebrew_year_days(year int) int {
	return int(hebrew_new_year(year + 1) - hebrew_new_year(year))
}

// hebrew_month_lengths lists the month lengths of `year`, Tishrei first.
fn hebrew_month_lengths(year int) []int {
	leap := hebrew_is_leap(year)
	days := hebrew_year_days(year)
	mut lengths := []int{cap: 13}
	lengths << 30 // Tishrei
	lengths << if days % 10 == 5 { 30 } else { 29 } // Heshvan: 30 in a complete year
	lengths << if days % 10 == 3 { 29 } else { 30 } // Kislev: 29 in a deficient year
	lengths << 29 // Tevet
	lengths << 30 // Shevat
	if leap {
		lengths << 30 // Adar I
		lengths << 29 // Adar II
	} else {
		lengths << 29 // Adar
	}
	lengths << 30 // Nisan
	lengths << 29 // Iyar
	lengths << 30 // Sivan
	lengths << 29 // Tammuz
	lengths << 30 // Av
	lengths << 29 // Elul
	return lengths
}

// hebrew_month_code maps a month position to its CLDR code. Adar I is the
// leap month M05L, so in a leap year every later month shifts by one.
fn hebrew_month_code(year int, month int) MonthCode {
	if hebrew_is_leap(year) {
		if month == 6 {
			return MonthCode{
				number: 5
				leap:   true
			}
		}
		if month > 6 {
			return MonthCode{
				number: u8(month - 1)
			}
		}
	}
	return MonthCode{
		number: u8(month)
	}
}

// hebrew_from_date converts Hebrew fields to days since 1970-01-01.
fn hebrew_from_date(f DateFields) !i64 {
	if f.year < -999_999 || f.year > 999_999 {
		return calendar_error(.out_of_range, 'year out of range: ${f.year}')
	}
	lengths := hebrew_month_lengths(f.year)
	if f.month < 1 || f.month > lengths.len {
		return calendar_error(.invalid_date, 'Hebrew month out of range: ${f.month}')
	}
	if f.day < 1 || f.day > lengths[f.month - 1] {
		return calendar_error(.invalid_date, 'Hebrew day out of range: ${f.day}')
	}
	mut days_in_months := f.day - 1
	for m in 0 .. f.month - 1 {
		days_in_months += lengths[m]
	}
	return epoch_days_from_jdn(hebrew_new_year(f.year) + days_in_months)
}

// hebrew_to_date converts days since 1970-01-01 to Hebrew fields.
fn hebrew_to_date(days i64) !DateFields {
	// Keep the proleptic arithmetic inside the year range of
	// hebrew_from_date so the i64 molad calculation cannot overflow.
	if days < -400_000_000 || days > 400_000_000 {
		return calendar_error(.out_of_range, 'Hebrew date out of range')
	}
	jdn := jdn_from_epoch_days(days)
	gy, _, _ := civil_from_days(days)
	mut year := gy + 3761 // Tishrei falls in September or October
	for hebrew_new_year(year) > jdn {
		year--
	}
	for hebrew_new_year(year + 1) <= jdn {
		year++
	}
	if year < -999_999 || year > 999_999 {
		return calendar_error(.out_of_range, 'Hebrew year out of range: ${year}')
	}
	lengths := hebrew_month_lengths(year)
	mut doy := int(jdn - hebrew_new_year(year))
	mut month := 1
	for month < lengths.len && doy >= lengths[month - 1] {
		doy -= lengths[month - 1]
		month++
	}
	return DateFields{
		year:       year
		month:      month
		month_code: hebrew_month_code(year, month)
		day:        doy + 1
		era:        'am'
		era_year:   year
	}
}
