import time

fn fixed_time() time.Time {
	return time.Time{
		year:   1980
		month:  7
		day:    11
		hour:   21
		minute: 23
		second: 42
	}
}

fn test_smonth_falls_back_for_out_of_range_months() {
	assert time.Time{}.smonth() == '---'
	assert time.Time{ month: -1 }.smonth() == '---'
	assert time.Time{ month: 13 }.smonth() == '---'
	assert time.Time{ month: 1 }.smonth() == 'Jan'
	assert time.Time{ month: 12 }.smonth() == 'Dec'
}

fn test_is_zero_distinguishes_the_zero_value() {
	assert time.Time{}.is_zero()
	assert !time.Time{}.as_local().is_zero()
	assert !time.unix(0).is_zero()
	assert !time.Time{ nanosecond: 1 }.is_zero()
}

fn test_utc_to_local_keeps_a_located_time() {
	loc := time.load_location('America/New_York')!
	located := time.unix(0).in(loc)!
	assert located.has_location()
	assert located.utc_to_local() == located
}

fn test_get_fmt_handles_missing_date_or_time_parts() {
	t := fixed_time()
	assert t.get_fmt_time_str(.no_time) == ''
	assert t.get_fmt_date_str(.dot, .no_date) == ''
	assert t.get_fmt_str(.dot, .no_time, .no_date) == ''
	assert t.get_fmt_str(.dot, .hhmm24, .no_date) == '21:23'
	assert t.get_fmt_str(.dot, .no_time, .yyyymmdd) == '1980.07.11'
	assert t.get_fmt_str(.dot, .hhmm24, .yyyymmdd) == '1980.07.11 21:23'
}

fn test_ordinal_suffix_for_teens_and_tens() {
	for day, expected in {
		1:  '1st'
		2:  '2nd'
		3:  '3rd'
		4:  '4th'
		11: '11th'
		12: '12th'
		13: '13th'
		21: '21st'
		22: '22nd'
		23: '23rd'
		31: '31st'
	} {
		t := time.Time{ year: 2024, month: 1, day: day }
		assert t.custom_format('Do') == expected, 'day ${day}'
	}
}

fn test_day_of_year_ordinal_suffix() {
	first := time.new(year: 2023, month: 1, day: 1)
	for day in [111, 112, 113, 211, 212, 213, 311, 312, 313] {
		assert first.add_days(day - 1).custom_format('DDDo') == '${day}th'
	}
	for day, expected in {
		121: '121st'
		122: '122nd'
		123: '123rd'
	} {
		assert first.add_days(day - 1).custom_format('DDDo') == expected
	}
}

fn test_update_http_header_is_a_no_op_for_the_same_second() {
	mut buf := [29]u8{}
	stamp := i64(1735689600)
	unsafe { time.unix(stamp).write_http_header(&buf[0], buf.len)! }
	before := buf[..].bytestr()
	unsafe { time.update_http_header(&buf[0], buf.len, stamp, stamp)! }
	assert buf[..].bytestr() == before
}

fn test_strftime_pads_a_location_zone_name() {
	loc := time.load_location('America/New_York')!
	t := time.unix(0).in(loc)!
	assert t.strftime('%Z') == 'EST'
	assert t.strftime('%_5Z') == '  EST'
	assert t.strftime('%05Z') == '00EST'
}
