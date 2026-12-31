module time

fn check_hebrew_date(year int, month int, day int, gy int, gm int, gd int) ! {
	days := CalendarKind.hebrew.from_date(DateFields{
		year:  year
		month: month
		day:   day
	})!
	assert days == i64(days_from_civil(gy, gm, gd)), '${year}-${month}-${day}'
	back := CalendarKind.hebrew.to_date(days)!
	assert back.year == year, '${year}-${month}-${day}: year ${back.year}'
	assert back.month == month, '${year}-${month}-${day}: month ${back.month}'
	assert back.day == day, '${year}-${month}-${day}: day ${back.day}'
	assert (back.era or { '' }) == 'am'
	assert (back.era_year or { 0 }) == year
}

fn test_hebrew_known_dates() ! {
	// 1 Tishrei is Rosh Hashanah; the other dates were checked against Hebcal.
	check_hebrew_date(5784, 1, 1, 2023, 9, 16)!
	check_hebrew_date(5785, 1, 1, 2024, 10, 3)!
	check_hebrew_date(5783, 1, 1, 2022, 9, 26)!
	check_hebrew_date(5786, 1, 1, 2025, 9, 23)!
	check_hebrew_date(5781, 1, 1, 2020, 9, 19)!
	// 25 Kislev 5784 is the first day of Chanukah.
	check_hebrew_date(5784, 3, 25, 2023, 12, 8)!
	// 15 Nisan 5784 is the first day of Pesach; Nisan is month 8 in a leap year.
	check_hebrew_date(5784, 8, 15, 2024, 4, 23)!
}

fn test_hebrew_month_codes() ! {
	// 5784 is a leap year: Adar I is M05L and Adar II is M06.
	for month in 1 .. 14 {
		first := CalendarKind.hebrew.from_date(DateFields{
			year:  5784
			month: month
			day:   1
		})!
		f := CalendarKind.hebrew.to_date(first)!
		assert f.month == month
		if month == 6 {
			assert f.month_code == (MonthCode{ number: 5, leap: true })
		} else if month > 6 {
			assert f.month_code == (MonthCode{ number: u8(month - 1) })
		} else {
			assert f.month_code == (MonthCode{ number: u8(month) })
		}
	}
	// 5785 is common: Adar is M06 and Elul is M12.
	elul := CalendarKind.hebrew.to_date(CalendarKind.hebrew.from_date(DateFields{
		year:  5785
		month: 12
		day:   1
	})!)!
	assert elul.month_code == (MonthCode{ number: 12 })
	// Nisan keeps M07 in both a common and a leap year.
	nisan_common := CalendarKind.hebrew.to_date(CalendarKind.hebrew.from_date(DateFields{
		year:  5785
		month: 7
		day:   1
	})!)!
	nisan_leap := CalendarKind.hebrew.to_date(CalendarKind.hebrew.from_date(DateFields{
		year:  5784
		month: 8
		day:   1
	})!)!
	assert nisan_common.month_code == (MonthCode{ number: 7 })
	assert nisan_leap.month_code == (MonthCode{ number: 7 })
	// A month code resolves to the same day as its ordinal.
	by_code := CalendarKind.hebrew.from_date(DateFields{
		year:       5784
		month_code: MonthCode{ number: 5, leap: true }
		day:        1
	})!
	by_month := CalendarKind.hebrew.from_date(DateFields{
		year:  5784
		month: 6
		day:   1
	})!
	assert by_code == by_month
}

fn test_hebrew_year_lengths_and_month_counts() {
	mut year_lengths := map[int]int{}
	mut month_counts := map[int]int{}
	for year in 5700 .. 5900 {
		leap := hebrew_is_leap(year)
		length := CalendarKind.hebrew.days_in_year(year)
		months := CalendarKind.hebrew.months_in_year(year)
		assert length in [353, 354, 355, 383, 384, 385], '${year}: ${length}'
		assert months == (if leap { 13 } else { 12 }), '${year}: ${months}'
		assert (length > 365) == leap, '${year}: ${length}'
		year_lengths[length]++
		month_counts[months]++
	}
	// All six possible year lengths occur across the century.
	for length in [353, 354, 355, 383, 384, 385] {
		assert year_lengths[length] > 0, 'missing year length ${length}'
	}
	assert month_counts[12] > 0
	assert month_counts[13] > 0
}

fn test_hebrew_month_lengths_match_year() {
	for year in 5770 .. 5790 {
		lengths := hebrew_month_lengths(year)
		assert lengths.len == (if hebrew_is_leap(year) { 13 } else { 12 })
		mut total := 0
		for length in lengths {
			assert length == 29 || length == 30
			total += length
		}
		assert total == hebrew_year_days(year)
	}
}

fn test_hebrew_round_trip_19_year_cycles() ! {
	// Every day of three complete Metonic cycles converts both ways.
	for cycle in [5760, 5780, 5800] {
		start := CalendarKind.hebrew.from_date(DateFields{
			year:  cycle
			month: 1
			day:   1
		})!
		end := CalendarKind.hebrew.from_date(DateFields{
			year:  cycle + 19
			month: 1
			day:   1
		})!
		mut days := start
		for days < end {
			f := CalendarKind.hebrew.to_date(days)!
			assert f.day >= 1 && f.day <= 30
			assert f.month >= 1 && f.month <= hebrew_month_lengths(f.year).len
			back := CalendarKind.hebrew.from_date(f)!
			assert back == days, 'day ${days} did not round-trip'
			days++
		}
	}
}

fn test_hebrew_invalid_dates() {
	invalid := [
		DateFields{ year: 5785, month: 13, day: 1 }, // month 13 only in leap years
		DateFields{ year: 5784, month: 14, day: 1 },
		DateFields{ year: 5784, month: 1, day: 31 }, // Tishrei has 30 days
		DateFields{ year: 5784, month: 1, day: 0 },
		DateFields{ year: 5784, month: 0, day: 1 },
		DateFields{ year: 1_000_000, month: 1, day: 1 },
	]
	for f in invalid {
		if _ := CalendarKind.hebrew.from_date(f) {
			assert false, 'expected an error for year ${f.year} month ${f.month} day ${f.day}'
		}
	}
	if _ := CalendarKind.hebrew.from_date(DateFields{
		year:       5785
		month_code: MonthCode{ number: 5, leap: true }
		day:        1
	}) {
		assert false, 'M05L does not exist in a common year'
	}
}
