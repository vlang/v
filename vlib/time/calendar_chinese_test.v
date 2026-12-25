module time

// Tests for the Chinese and Dangi lunisolar calendars.

fn expect_calendar_error(kind CalendarErrorKind, err IError) {
	assert err is CalendarError
	assert (err as CalendarError).kind == kind
}

fn test_chinese_new_year_dates() {
	dates := [
		[2000, 2, 5],
		[2023, 1, 22],
		[2024, 2, 10],
	]
	for d in dates {
		days := i64(days_from_civil(d[0], d[1], d[2]))
		f := chinese_to_date(days) or { panic(err) }
		assert f.year == d[0]
		assert f.month == 1
		assert f.month_code.number == 1
		assert !f.month_code.leap
		assert f.day == 1
		back := chinese_from_date(DateFields{
			year:  d[0]
			month: 1
			day:   1
		}) or { panic(err) }
		assert back == days
	}
}

fn test_chinese_leap_month_2023() {
	// 2023 had a leap second month, from 2023-03-22 to 2023-04-19,
	// so 2023-04-01 is M02L in the third ordinal month.
	f := chinese_to_date(i64(days_from_civil(2023, 4, 1))) or { panic(err) }
	assert f.year == 2023
	assert f.month == 3
	assert f.month_code.number == 2
	assert f.month_code.leap
	leap_start := i64(days_from_civil(2023, 3, 22))
	// The dispatcher resolves the month code to its ordinal position.
	by_code := CalendarKind.chinese.from_date(DateFields{
		year:       2023
		month_code: MonthCode{
			number: 2
			leap:   true
		}
		day:        1
	}) or { panic(err) }
	assert by_code == leap_start
	by_ordinal := chinese_from_date(DateFields{
		year:  2023
		month: 3
		day:   1
	}) or { panic(err) }
	assert by_ordinal == leap_start
}

fn test_chinese_roundtrip() {
	mut days := chinese_from_date(DateFields{
		year:  1900
		month: 1
		day:   1
	}) or { panic(err) }
	mut count := 0
	for {
		f := chinese_to_date(days) or { break }
		back := chinese_from_date(f) or { panic(err) }
		assert back == days
		days++
		count++
	}
	assert count > 365 * 200
	if _ := chinese_to_date(days) {
		assert false, 'expected an error after the last tabulated year'
	} else {
		expect_calendar_error(.out_of_range, err)
	}
}

fn test_dangi_roundtrip() {
	mut days := dangi_from_date(DateFields{
		year:  1900
		month: 1
		day:   1
	}) or { panic(err) }
	mut count := 0
	for {
		f := dangi_to_date(days) or { break }
		back := dangi_from_date(f) or { panic(err) }
		assert back == days
		days++
		count++
	}
	assert count > 365 * 200
	if _ := dangi_to_date(days) {
		assert false, 'expected an error after the last tabulated year'
	} else {
		expect_calendar_error(.out_of_range, err)
	}
}

fn test_dangi_and_chinese_disagree_in_2012() {
	// The Korean and Chinese calendars used different leap months in 2012:
	// ICU4X documents 2012-04-23 as M03L in Dangi but M04 in Chinese.
	a := i64(days_from_civil(2012, 4, 23))
	chinese_a := chinese_to_date(a) or { panic(err) }
	dangi_a := dangi_to_date(a) or { panic(err) }
	assert chinese_a.month_code.number == 4
	assert !chinese_a.month_code.leap
	assert dangi_a.month_code.number == 3
	assert dangi_a.month_code.leap
	b := i64(days_from_civil(2012, 5, 23))
	chinese_b := chinese_to_date(b) or { panic(err) }
	dangi_b := dangi_to_date(b) or { panic(err) }
	assert chinese_b.month_code.number == 4
	assert chinese_b.month_code.leap
	assert dangi_b.month_code.number == 4
	assert !dangi_b.month_code.leap
}

fn test_chinese_invalid_dates() {
	bad := [
		DateFields{
			year:  2023
			month: 0
			day:   1
		},
		DateFields{
			year:  2023
			month: 14
			day:   1
		},
		DateFields{
			year:  2023
			month: 1
			day:   0
		},
		DateFields{
			year:  2023
			month: 1
			day:   31
		},
		DateFields{
			year:       2023
			month:      2
			month_code: MonthCode{
				number: 1
			}
			day:        1
		},
	]
	for f in bad {
		if _ := chinese_from_date(f) {
			assert false, 'expected an error for ${f}'
		} else {
			expect_calendar_error(.invalid_date, err)
		}
	}
}

fn test_chinese_out_of_range() {
	if _ := chinese_to_date(i64(days_from_civil(1899, 12, 31))) {
		assert false, 'expected an error before the first tabulated year'
	} else {
		expect_calendar_error(.out_of_range, err)
	}
	if _ := chinese_to_date(i64(days_from_civil(2110, 1, 1))) {
		assert false, 'expected an error after the last tabulated year'
	} else {
		expect_calendar_error(.out_of_range, err)
	}
	if _ := chinese_from_date(DateFields{
		year:  1899
		month: 1
		day:   1
	}) {
		assert false, 'expected an error for an untabulated year'
	} else {
		expect_calendar_error(.out_of_range, err)
	}
	if _ := dangi_from_date(DateFields{
		year:  2110
		month: 1
		day:   1
	}) {
		assert false, 'expected an error for an untabulated year'
	} else {
		expect_calendar_error(.out_of_range, err)
	}
}
