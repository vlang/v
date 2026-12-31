module time

fn check_roundtrip(k CalendarKind, from i64, to i64) ! {
	for day in from .. to {
		f := k.to_date(day)!
		back := k.from_date(f)!
		assert back == day, '${k.id()} roundtrip failed at ${day}: ${f.year}-${f.month}-${f.day} -> ${back}'
	}
}

fn test_parse_month_code_requires_two_digits() {
	assert parse_month_code('M01')!.str() == 'M01'
	assert parse_month_code('M05L')!.str() == 'M05L'
	for code in ['M1x', 'M+1', 'M1xL', 'M+1L'] {
		parse_month_code(code) or {
			assert err.msg() == 'invalid month code: "${code}"'
			continue
		}
		assert false, 'accepted ${code}'
	}
}

fn test_iso_epoch_and_roundtrip() {
	f := CalendarKind.iso8601.to_date(0)!
	assert f.year == 1970
	assert f.month == 1
	assert f.day == 1
	assert CalendarKind.iso8601.from_date(f)! == 0
	check_roundtrip(.iso8601, -20_000, 20_000)!
}

fn test_gregorian_eras() {
	ce := CalendarKind.gregory.to_date(i64(days_from_civil(1, 1, 1)))!
	assert (ce.era or { '' }) == 'ce'
	assert (ce.era_year or { 0 }) == 1
	bce := CalendarKind.gregory.to_date(i64(days_from_civil(0, 12, 31)))!
	assert (bce.era or { '' }) == 'bce'
	assert (bce.era_year or { 0 }) == 1
}

fn test_julian_alignment_with_gregorian() {
	j := CalendarKind.julian.to_date(0)!
	assert j.year == 1969
	assert j.month == 12
	assert j.day == 19
	check_roundtrip(.julian, -20_000, 20_000)!
}

fn test_buddhist_and_roc() {
	b := CalendarKind.buddhist.to_date(i64(days_from_civil(2024, 1, 1)))!
	assert b.year == 2567
	assert (b.era or { '' }) == 'be'
	r := CalendarKind.roc.to_date(i64(days_from_civil(2024, 1, 1)))!
	assert r.year == 113
	assert (r.era or { '' }) == 'roc'
	check_roundtrip(.buddhist, -20_000, 20_000)!
	check_roundtrip(.roc, -20_000, 20_000)!
}

fn test_julian_leap_years() {
	assert CalendarKind.julian.in_leap_year(1900)
	assert !CalendarKind.julian.in_leap_year(1901)
	assert !CalendarKind.gregory.in_leap_year(1900)
}

fn test_buddhist_leap_years() {
	assert CalendarKind.buddhist.in_leap_year(2567)
	assert !CalendarKind.buddhist.in_leap_year(2568)
}

fn test_roc_leap_years() {
	assert CalendarKind.roc.in_leap_year(113)
	assert !CalendarKind.roc.in_leap_year(112)
}

fn test_japanese_eras() {
	reiwa := CalendarKind.japanese.to_date(i64(days_from_civil(2024, 1, 1)))!
	assert (reiwa.era or { '' }) == 'reiwa'
	assert (reiwa.era_year or { 0 }) == 6
	heisei := CalendarKind.japanese.to_date(i64(days_from_civil(1990, 1, 1)))!
	assert (heisei.era or { '' }) == 'heisei'
	assert (heisei.era_year or { 0 }) == 2
	check_roundtrip(.japanese, -20_000, 20_000)!
}

fn test_persian_nowruz() {
	d := CalendarKind.persian.from_date(DateFields{
		year:  1403
		month: 1
		day:   1
	})!
	assert d == i64(days_from_civil(2024, 3, 20))
	f := CalendarKind.persian.to_date(d)!
	assert f.year == 1403
	assert f.month == 1
	assert f.day == 1
	assert (f.era or { '' }) == 'ap'
	check_roundtrip(.persian, -20_000, 20_000)!
}

fn test_indian_roundtrip() {
	check_roundtrip(.indian, -20_000, 20_000)!
}

fn test_coptic_and_ethiopic_roundtrip() {
	check_roundtrip(.coptic, -20_000, 20_000)!
	check_roundtrip(.ethiopic, -20_000, 20_000)!
	check_roundtrip(.ethioaa, -20_000, 20_000)!
}

fn test_islamic_tabular_epoch() {
	civil := CalendarKind.islamic_civil.to_date(i64(days_from_civil(622, 7, 19)))!
	assert civil.year == 1
	assert civil.month == 1
	assert civil.day == 1
	check_roundtrip(.islamic_civil, -20_000, 20_000)!
	check_roundtrip(.islamic_tbla, -20_000, 20_000)!
}

fn test_month_code_resolution() {
	f := CalendarKind.persian.from_date(DateFields{
		year:       1403
		month_code: MonthCode{
			number: 1
		}
		day:        1
	})!
	assert f == i64(days_from_civil(2024, 3, 20))
}

fn test_month_and_year_lengths() {
	f := CalendarKind.gregory.to_date(i64(days_from_civil(2024, 2, 10)))!
	assert CalendarKind.gregory.days_in_month(f)! == 29
	assert CalendarKind.gregory.months_in_year(2024) == 12
	assert CalendarKind.gregory.days_in_year(2024) == 366
	assert CalendarKind.gregory.in_leap_year(2024)
	assert !(CalendarKind.gregory.in_leap_year(2023))
}

fn test_persian_leap_year_and_esfand_length() ! {
	k := CalendarKind.persian
	assert !k.in_leap_year(1402)
	assert k.in_leap_year(1403)
	if _ := plain_date(DateFields{ year: 1402, month: 12, day: 30 }, k) {
		assert false, 'Esfand 1402 only has 29 days'
	}
	last := plain_date(DateFields{ year: 1403, month: 12, day: 30 }, k)!
	assert last.fields()!.day == 30
}
