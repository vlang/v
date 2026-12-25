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

fn test_json_unquote_escapes() {
	assert plain_time_from_json_string('"12\\u003a34\\u003a56"')!.to_string() == '12:34:56'
	plain_date_from_json_string('not json') or { assert err.msg().contains('JSON') }
}
