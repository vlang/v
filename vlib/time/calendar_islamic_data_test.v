module time

fn umalqura_gregorian_day(year int, month int, day int) i64 {
	return gregory_from_date(DateFields{
		year:  year
		month: month
		day:   day
	}) or { panic(err) }
}

fn test_umalqura_known_dates() {
	// 1 Muharram 1445 = 2023-07-19, 1 Ramadan 1445 = 2024-03-11 and
	// 1 Shawwal 1445 = 2024-04-10 in the Umm al-Qura calendar.
	// 1444 and 1443 starts are included as additional anchors.
	cases := [
		[1443, 1, 1, 2021, 8, 9],
		[1444, 1, 1, 2022, 7, 30],
		[1445, 1, 1, 2023, 7, 19],
		[1445, 9, 1, 2024, 3, 11],
		[1445, 10, 1, 2024, 4, 10],
	]
	for c in cases {
		want := umalqura_gregorian_day(c[3], c[4], c[5])
		got := islamic_umalqura_from_date(islamic_fields(c[0], c[1], c[2])) or {
			panic('no day for ${c[0]}-${c[1]}-${c[2]}: ${err}')
		}
		assert got == want, '${c[0]}-${c[1]}-${c[2]} is ${got}, expected ${want}'
		f := umalqura_date_from_days(want) or { panic('no fields for ${want}') }
		assert f.year == c[0], '${want} year ${f.year}, expected ${c[0]}'
		assert f.month == c[1], '${want} month ${f.month}, expected ${c[1]}'
		assert f.day == c[2], '${want} day ${f.day}, expected ${c[2]}'
	}
}

fn test_umalqura_month_lengths_cover_each_year() {
	assert umalqura_year_starts.len == umalqura_month_masks.len + 1
	for year in umalqura_first_year .. umalqura_last_year + 1 {
		mut total := 0
		for month in 1 .. 13 {
			length := umalqura_month_days(year, month) or {
				panic('missing ${year}-${month}')
			}
			assert length == 29 || length == 30
			total += length
		}
		start := umalqura_year_start(year) or { panic('missing year ${year}') }
		end := umalqura_year_starts[year - umalqura_first_year + 1]
		assert i64(total) == end - start, 'year ${year} sums to ${total}, table says ${end - start}'
		assert total == 354 || total == 355, 'year ${year} has ${total} days'
	}
}

fn test_umalqura_roundtrip_every_day() {
	start := umalqura_year_starts[0]
	end := umalqura_year_starts[umalqura_year_starts.len - 1]
	mut days := start
	for days < end {
		f := umalqura_date_from_days(days) or { panic('missing day ${days}') }
		assert f.year >= umalqura_first_year && f.year <= umalqura_last_year
		assert f.month >= 1 && f.month <= 12
		assert f.day >= 1 && f.day <= 30
		back := islamic_umalqura_from_date(f) or { panic('cannot convert ${f} back: ${err}') }
		assert back == days, '${days} -> ${f} -> ${back}'
		days++
	}
}

fn test_umalqura_outside_range_returns_none() {
	start := umalqura_year_starts[0]
	end := umalqura_year_starts[umalqura_year_starts.len - 1]
	assert umalqura_year_start(umalqura_first_year - 1) == none
	assert umalqura_year_start(umalqura_last_year + 1) == none
	assert umalqura_month_days(umalqura_first_year - 1, 12) == none
	assert umalqura_month_days(umalqura_last_year + 1, 1) == none
	assert umalqura_month_days(umalqura_first_year, 0) == none
	assert umalqura_month_days(umalqura_first_year, 13) == none
	assert umalqura_date_from_days(start - 1) == none
	assert umalqura_date_from_days(end) == none
}

fn test_umalqura_falls_back_to_civil_outside_range() {
	start := umalqura_year_starts[0]
	end := umalqura_year_starts[umalqura_year_starts.len - 1]
	for days in [start - 1, end] {
		f := islamic_umalqura_to_date(days)
		civil := islamic_civil_to_date(days)
		assert f.year == civil.year, '${days}: ${f.year} != ${civil.year}'
		assert f.month == civil.month, '${days}: ${f.month} != ${civil.month}'
		assert f.day == civil.day, '${days}: ${f.day} != ${civil.day}'
	}
}
