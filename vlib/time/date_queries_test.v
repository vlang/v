module time

fn dq_day(year int, month int, day int) i64 {
	return i64(days_from_civil(year, month, day))
}

fn dq_date(year int, month int, day int, calendar CalendarKind) !PlainDate {
	return plain_date(DateFields{
		year:  year
		month: month
		day:   day
	}, calendar)!
}

fn dq_all_kinds() []CalendarKind {
	return [
		CalendarKind.iso8601,
		CalendarKind.gregory,
		CalendarKind.julian,
		CalendarKind.buddhist,
		CalendarKind.japanese,
		CalendarKind.roc,
		CalendarKind.persian,
		CalendarKind.indian,
		CalendarKind.coptic,
		CalendarKind.ethiopic,
		CalendarKind.ethioaa,
		CalendarKind.hebrew,
		CalendarKind.islamic_civil,
		CalendarKind.islamic_tbla,
		CalendarKind.islamic_umalqura,
		CalendarKind.islamic_rgsa,
		CalendarKind.chinese,
		CalendarKind.dangi,
	]
}

fn test_date_queries_gregorian_boundaries() {
	d := dq_date(2024, 3, 20, .gregory)!
	assert (d.start_of_month()!).iso_days == dq_day(2024, 3, 1)
	assert (d.end_of_month()!).iso_days == dq_day(2024, 3, 31)
	assert (d.start_of_year()!).iso_days == dq_day(2024, 1, 1)
	assert (d.end_of_year()!).iso_days == dq_day(2024, 12, 31)
	assert (d.start_of_week(.monday)!).iso_days == dq_day(2024, 3, 18)
	assert (d.end_of_week(.monday)!).iso_days == dq_day(2024, 3, 24)
	assert (d.start_of_week(.sunday)!).iso_days == dq_day(2024, 3, 17)
	assert (d.end_of_week(.sunday)!).iso_days == dq_day(2024, 3, 23)
	assert d.quarter()! == 1
	// February in a leap year still ends on its own last day.
	feb := dq_date(2024, 2, 10, .gregory)!
	assert (feb.end_of_month()!).iso_days == dq_day(2024, 2, 29)
}

fn test_date_queries_comparisons_and_projection() {
	d := dq_date(2024, 3, 20, .gregory)!
	same := d.with_calendar(.persian)
	later := dq_date(2024, 4, 2, .gregory)!
	assert d.min(later).iso_days == d.iso_days
	assert later.min(d).iso_days == d.iso_days
	assert d.max(later).iso_days == later.iso_days
	assert later.max(d).iso_days == later.iso_days
	assert d.is_same_day(same)
	same_month := dq_date(2024, 3, 31, .gregory)!
	assert d.is_same_month(same_month)!
	assert (d.is_same_month(later)!) == false
	// A month is only shared inside one calendar.
	assert (d.is_same_month(same)!) == false
	same_year := dq_date(2024, 12, 31, .gregory)!
	assert d.is_same_year(same_year)!
	other_year := dq_date(2023, 12, 31, .gregory)!
	assert (d.is_same_year(other_year)!) == false
	assert d.is_equal_calendar(dq_date(2024, 1, 1, .gregory)!)
	assert d.is_equal_calendar(same) == false
	us_weekend := [Weekday.saturday, Weekday.sunday]
	assert d.is_weekend(us_weekend) == false
	assert d.is_weekday(us_weekend)
	saturday := dq_date(2024, 3, 23, .gregory)!
	assert saturday.is_weekend(us_weekend)
	assert saturday.is_weekday(us_weekend) == false
	assert saturday.is_weekend([Weekday.friday]) == false
	tm := plain_time(13, 45, 30, 0)!
	dt := d.to_plain_date_time(tm)
	assert dt.date.iso_days == d.iso_days
	assert dt.time.hour() == 13
	assert dt.time.minute() == 45
	ym := d.to_plain_year_month()!
	assert ym.year()! == 2024
	assert ym.month()! == 3
	md := d.to_plain_month_day()!
	assert (md.month_code()!).number == 3
	assert md.day()! == 20
}

fn test_date_queries_persian_anchor() {
	nowruz := dq_date(1403, 1, 1, .persian)!
	assert nowruz.iso_days == dq_day(2024, 3, 20)
	// The anchor also holds from the Gregorian side.
	anchor := dq_date(2024, 3, 20, .gregory)!
	persian_fields := anchor.with_calendar(.persian).fields()!
	assert persian_fields.year == 1403
	assert persian_fields.month == 1
	assert persian_fields.day == 1
	assert nowruz.day_of_week() == 3 // Wednesday
	assert (nowruz.start_of_week(.saturday)!).iso_days == dq_day(2024, 3, 16)
	assert (nowruz.end_of_week(.saturday)!).iso_days == dq_day(2024, 3, 22)
	assert (nowruz.start_of_month()!).iso_days == nowruz.iso_days
	assert (nowruz.start_of_year()!).iso_days == nowruz.iso_days
	assert (nowruz.end_of_month()!).iso_days == dq_day(2024, 4, 19)
	next := dq_date(1404, 1, 1, .persian)!
	assert (nowruz.end_of_year()!).iso_days == next.iso_days - 1
	assert (next.start_of_year()!).iso_days == next.iso_days
	assert nowruz.quarter()! == 1
	mehr := dq_date(1403, 7, 1, .persian)!
	assert mehr.quarter()! == 3
	// fa-IR week info: weeks start on Saturday with one minimal day.
	assert (nowruz.weeks_in_month(.saturday, 1)!) == 5
	assert (nowruz.weeks_in_year(.saturday, 1)!) == 52
	assert (nowruz.week_of_year(.saturday, 1)!) == 1
	assert (nowruz.year_of_week(.saturday, 1)!) == 1403
	last := dq_date(1403, 12, 30, .persian)!
	assert (last.week_of_year(.saturday, 1)!) == 1
	assert (last.year_of_week(.saturday, 1)!) == 1404
}

fn test_date_queries_weeks_en_us() {
	march := dq_date(2024, 3, 1, .gregory)!
	assert (march.weeks_in_month(.sunday, 1)!) == 6
	assert (march.weeks_in_year(.sunday, 1)!) == 52
	dec31 := dq_date(2021, 12, 31, .gregory)!
	assert (dec31.week_of_year(.sunday, 1)!) == 1
	assert (dec31.year_of_week(.sunday, 1)!) == 2022
	jan1 := dq_date(2021, 1, 1, .gregory)!
	assert (jan1.week_of_year(.sunday, 1)!) == 1
	assert (jan1.year_of_week(.sunday, 1)!) == 2021
}

fn test_date_queries_weeks_iso() {
	d := dq_date(2024, 3, 20, .iso8601)!
	assert (d.weeks_in_month(.monday, 4)!) == 4
	assert (d.weeks_in_year(.monday, 4)!) == 52
	assert (d.week_of_year(.monday, 4)!) == 12
	assert (d.year_of_week(.monday, 4)!) == 2024
	new_year := dq_date(2021, 1, 1, .iso8601)!
	assert (new_year.week_of_year(.monday, 4)!) == 53
	assert (new_year.year_of_week(.monday, 4)!) == 2020
	shifted := dq_date(2019, 12, 30, .iso8601)!
	assert (shifted.week_of_year(.monday, 4)!) == 1
	assert (shifted.year_of_week(.monday, 4)!) == 2020
	last := dq_date(2024, 12, 31, .iso8601)!
	assert (last.week_of_year(.monday, 4)!) == 1
	assert (last.year_of_week(.monday, 4)!) == 2025
	leap := dq_date(2020, 6, 1, .iso8601)!
	assert (leap.weeks_in_year(.monday, 4)!) == 53
}

fn test_date_queries_hebrew_leap_month() {
	adar2 := dq_date(5784, 7, 10, .hebrew)!
	assert adar2.iso_days == dq_day(2024, 3, 20)
	assert adar2.months_in_year()! == 13
	leap_year := adar2.in_leap_year()!
	assert leap_year
	code := adar2.month_code()!
	assert code.number == 6
	assert code.leap == false
	adar1 := dq_date(5784, 6, 1, .hebrew)!
	leap_code := adar1.month_code()!
	assert leap_code.number == 5
	assert leap_code.leap
	// A month code resolves back to the leap month.
	by_code := plain_date(DateFields{
		year:       5784
		month_code: MonthCode{ number: 5, leap: true }
		day:        1
	}, .hebrew)!
	assert by_code.iso_days == adar1.iso_days
	ym := adar2.to_plain_year_month()!
	assert ym.year()! == 5784
	md := adar2.to_plain_month_day()!
	assert (md.month_code()!).str() == 'M06'
}

fn test_month_day_comparison_ignores_the_source_year() ! {
	first := dq_date(2023, 3, 15, .iso8601)!.to_plain_month_day()!
	next_year := dq_date(2024, 3, 15, .iso8601)!.to_plain_month_day()!
	assert first == next_year
	assert first.compare(next_year) == 0
	other := dq_date(2023, 3, 15, .gregory)!.to_plain_month_day()!
	assert !first.equals(other)
	assert first.compare(other) == next_year.compare(other)
	assert first.compare(other) != 0
	dec := dq_date(2023, 12, 31, .iso8601)!.to_plain_month_day()!
	jan := dq_date(2024, 1, 1, .iso8601)!.to_plain_month_day()!
	assert dec.compare(jan) == 1
	assert jan.compare(dec) == -1
	regular := dq_date(5784, 5, 1, .hebrew)!.to_plain_month_day()!
	leap := dq_date(5784, 6, 1, .hebrew)!.to_plain_month_day()!
	assert regular.compare(leap) == -1
	assert regular != leap
}

fn test_calendar_metadata_all_kinds() {
	kinds := dq_all_kinds()
	assert kinds.len == 18
	for k in kinds {
		assert k.days_in_week() == 7
		assert k.minimum_months_in_year() >= 12
		assert k.maximum_months_in_year() >= k.minimum_months_in_year()
		assert k.minimum_days_in_month() >= 1
		assert k.maximum_days_in_month() >= k.minimum_days_in_month()
		eras := k.eras()
		assert eras.len > 0, k.id()
		mut previous_start := i64(-100_000_001)
		for era in eras {
			assert era.id != '', k.id()
			assert era.start > previous_start, k.id()
			previous_start = era.start
			if end := era.end {
				assert end > era.start, k.id()
			}
		}
	}
}

fn test_calendar_metadata_values() {
	assert CalendarKind.gregory.minimum_months_in_year() == 12
	assert CalendarKind.gregory.maximum_months_in_year() == 12
	assert CalendarKind.gregory.minimum_days_in_month() == 28
	assert CalendarKind.gregory.maximum_days_in_month() == 31
	assert CalendarKind.coptic.minimum_months_in_year() == 13
	assert CalendarKind.coptic.maximum_months_in_year() == 13
	assert CalendarKind.coptic.minimum_days_in_month() == 5
	assert CalendarKind.coptic.maximum_days_in_month() == 30
	assert CalendarKind.hebrew.minimum_months_in_year() == 12
	assert CalendarKind.hebrew.maximum_months_in_year() == 13
	assert CalendarKind.hebrew.minimum_days_in_month() == 29
	assert CalendarKind.hebrew.maximum_days_in_month() == 30
	assert CalendarKind.chinese.maximum_months_in_year() == 13
	assert CalendarKind.islamic_civil.maximum_days_in_month() == 30

	greg := CalendarKind.gregory.eras()
	assert greg.len == 2
	assert greg[0].id == 'bce'
	assert greg[1].id == 'ce'
	assert (greg[0].end or { 0 }) == greg[1].start
	assert (greg[1].end or { -1 }) == -1

	hebrew := CalendarKind.hebrew.eras()
	assert hebrew.len == 1
	assert hebrew[0].id == 'am'
	assert hebrew[0].leap

	japanese := CalendarKind.japanese.eras()
	assert japanese.len == 7
	assert japanese[0].id == 'bce'
	assert japanese[japanese.len - 1].id == 'reiwa'
	assert (japanese[japanese.len - 1].end or { -1 }) == -1

	umalqura := CalendarKind.islamic_umalqura.eras()
	assert umalqura.len == 2
	assert umalqura[0].id == 'bh'
	assert umalqura[1].id == 'ah'
}

fn test_date_queries_invalid_inputs() {
	d := dq_date(2024, 3, 20, .gregory)!
	assert (d.weeks_in_month(.monday, 0) or { -1 }) == -1
	assert (d.weeks_in_month(.monday, 8) or { -1 }) == -1
	assert (d.weeks_in_year(.monday, 0) or { -1 }) == -1
	assert (d.week_of_year(.monday, 8) or { -1 }) == -1
	assert (d.year_of_week(.monday, 0) or { -1 }) == -1
	// A day the calendar cannot name must return an error, not panic.
	far := plain_date_from_iso_days(dq_day(1800, 1, 1), .chinese)!
	far.start_of_month() or {
		assert err.msg() != ''
		return
	}
	assert false, 'start_of_month must fail outside the Chinese table'
}
