module time

fn test_temporal_json_roundtrip() {
	d := plain_date(DateFields{
		year:  1403
		month: 1
		day:   1
	}, .persian)!
	assert plain_date_from_json_string(d.to_json())! == d

	t := plain_time(12, 34, 56, 789_000_000)!
	assert plain_time_from_json_string(t.to_json())! == t

	dt := plain_date_time(d, t)
	assert plain_date_time_from_json_string(dt.to_json())! == dt

	i := instant_from_unix(1_710_932_400, 123_456_789)!
	assert instant_from_json_string(i.to_json())! == i

	dur := CalendarDuration{
		years:  1
		months: 2
		days:   3
		hours:  4
	}
	assert calendar_duration_from_json_string(dur.to_json())!.str() == dur.str()
}

fn test_partial_date_json_roundtrip() {
	ym := plain_year_month(DateFields{
		year:  2024
		month: 3
	}, .iso8601)!
	assert ym.to_json() == '"2024-03"'
	assert plain_year_month_from_json_string(ym.to_json())! == ym
	assert plain_year_month_from_json_string('"+010000-03"')!.year()! == 10000

	md := plain_month_day(DateFields{
		month: 2
		day:   29
	}, .iso8601)!
	assert plain_month_day_from_json_string('"03-20[u-ca=iso8601]"')!.to_string() == '03-20'
	assert md.to_json() == '"02-29"'
	assert plain_month_day_from_json_string(md.to_json())! == md

	d := parse_plain_date('2024-03-20[u-ca=persian]')!
	pym := d.to_plain_year_month()!
	pmd := d.to_plain_month_day()!
	assert pym.to_json() == d.to_json()
	assert pmd.to_json() == d.to_json()
	assert plain_year_month_from_json_string(pym.to_json())! == pym
	assert plain_month_day_from_json_string(pmd.to_json())! == pmd
}

fn test_iso_month_day_json_omits_reference_year() {
	for date, year in {
		'2024-03-20': 1970
		'2024-02-29': 1972
	} {
		original := parse_plain_date(date)!.to_plain_month_day()!
		assert original.fields()!.year == 2024
		encoded := original.to_json()
		assert encoded == '"${date[5..]}"'
		decoded := plain_month_day_from_json_string(encoded)!
		assert decoded.to_string() == date[5..]
		assert decoded.fields()!.year == year
		assert decoded != original
	}
}

fn test_json_unquote_escapes() {
	assert plain_time_from_json_string('"12\\u003a34\\u003a56"')!.to_string() == '12:34:56'
	plain_date_from_json_string('not json') or { assert err.msg().contains('JSON') }
}
