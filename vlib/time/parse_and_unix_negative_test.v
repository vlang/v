import time

fn test_parse() {
	s := '2018-01-27 12:48:34'
	t := time.parse(s) or {
		assert false, '> failing format: ${s} | err: ${err}'
		return
	}
	assert t.year == 2018 && t.month == 1 && t.day == 27 && t.hour == 12 && t.minute == 48
		&& t.second == 34
	assert t.unix() == 1517057314
}

fn test_parse_invalid() {
	if _ := time.parse('Invalid time string') {
		assert false
	}
	assert true

	if _ := time.parse('2020-02-02 02.20.02') {
		assert false
	}
	assert true
}

fn test_parse_rfc2822() {
	s1 := 'Thu, 12 Dec 2019 06:07:45 GMT'
	t1 := time.parse_rfc2822(s1) or {
		assert false, '> failing format: ${s1} | err: ${err}'
		return
	}
	assert t1.year == 2019 && t1.month == 12 && t1.day == 12 && t1.hour == 6 && t1.minute == 7
		&& t1.second == 45
	assert t1.unix() == 1576130865
	s2 := 'Thu 12 Dec 2019 06:07:45 +0800'
	t2 := time.parse_rfc2822(s2) or {
		assert false, '> failing format: ${s2} | err: ${err}'
		return
	}
	assert t2.year == 2019 && t2.month == 12 && t2.day == 12 && t2.hour == 6 && t2.minute == 7
		&& t2.second == 45
	// 06:07:45 at +0800 is 22:07:45 UTC the day before.
	assert t2.unix() == 1576102065
	assert t2.zone()!.offset == 8 * time.seconds_per_hour
}

fn test_parse_rfc2822_invalid() {
	s3 := 'Thu 12 Foo 2019 06:07:45 +0800'
	time.parse_rfc2822(s3) or {
		assert true
		return
	}
	assert false
}

fn test_parse_iso8601() {
	formats := [
		'2020-06-05T15:38:06Z',
		'2020-06-05T15:38:06.015959Z',
		'2020-06-05T15:38:06.015959+00:00',
		'2020-06-05T15:38:06.015959+02:00',
		'2020-06-05T15:38:06.015959-02:00',
		'2020-11-05T15:38:06.015959Z',
	]
	times := [
		[2020, 6, 5, 15, 38, 6, 0],
		[2020, 6, 5, 15, 38, 6, 15959000],
		[2020, 6, 5, 15, 38, 6, 15959000],
		[2020, 6, 5, 13, 38, 6, 15959000],
		[2020, 6, 5, 17, 38, 6, 15959000],
		[2020, 11, 5, 15, 38, 6, 15959000],
	]
	for i, format in formats {
		parsed := time.parse_iso8601(format) or {
			assert false, '>>> failing format: ${format} | err: ${err}'
			continue
		}
		// the calendar fields keep the wall clock as written ...
		assert parsed.format_ss() == format[..10] + ' ' + format[11..19]
		// ... while `times` holds the UTC instant
		t := parsed.local_to_utc()
		year := times[i][0]
		assert t.year == year
		month := times[i][1]
		assert t.month == month
		day := times[i][2]
		assert t.day == day
		hour := times[i][3]
		assert t.hour == hour
		minute := times[i][4]
		assert t.minute == minute
		second := times[i][5]
		assert t.second == second
		nanosecond := times[i][6]
		assert t.nanosecond == nanosecond
	}
}

fn test_parse_iso8601_local() {
	format := '2020-06-05T15:38:06.015959'
	t := time.parse_iso8601(format) or {
		assert false, '> failing format: ${format} | err: ${err}'
		return
	}
	assert t.year == 2020
	assert t.month == 6
	assert t.day == 5
	assert t.hour == 15
	assert t.minute == 38
	assert t.second == 6
	assert t.nanosecond == 15959_000
}

fn test_parse_iso8601_invalid() {
	formats := [
		'',
		'2020-06-05X15:38:06.015959Z',
		'2020-06-05T15:38:06.015959X',
		'2020-06-05T15:38:06.015959+0000',
		'2020-06-05T',
		'2020-06-05Z',
		'2020-06-05+00:00',
		'15:38:06',
		'2020-06-32T15:38:06.015959',
		'2020-13-13T15:38:06.015959',
	]
	for format in formats {
		time.parse_iso8601(format) or {
			assert true
			continue
		}
		assert false
	}
}

fn test_parse_iso8601_rejects_zero_month_and_day() {
	for s in ['2020-01-0', '2020-01-00', '2020-00-01', '2020-0-0', '0000-00-00', '2020-01-00T10:00:00Z',
		'2020-00-01T10:00:00Z'] {
		if t := time.parse_iso8601(s) {
			assert false, '${s} should be rejected, got ${t}'
		}
	}
	if _ := time.parse_iso8601('2020-00-01') {
		assert false
	} else {
		assert err.msg().contains('month must be between 1 and 12')
	}
	if _ := time.parse_iso8601('2020-01-00') {
		assert false
	} else {
		assert err.msg().contains('day must be between 1 and 31')
	}
	t := time.parse_iso8601('2020-01-01')!
	assert t.month == 1
	assert t.day == 1
}

fn test_parse_iso8601_date_only() {
	format := '2020-06-05'
	t := time.parse_iso8601(format) or {
		assert false, '> failing format: ${format} | err: ${err}'
		return
	}
	assert t.year == 2020
	assert t.month == 6
	assert t.day == 5
	assert t.hour == 0
	assert t.minute == 0
	assert t.second == 0
	assert t.nanosecond == 0
}

fn check_invalid_date(s string) {
	if date := time.parse(s) {
		assert false, 'invalid date: "${s}" => "${date}"'
	}
	assert true
}

fn invalid_rfc3339(s string) string {
	if date := time.parse_rfc3339(s) {
		assert false, 'invalid date: "${s}" => "${date}"'
	} else {
		assert true
		return err.str()
	}
	return ''
}

fn test_invalid_dates_should_error_during_parse() {
	check_invalid_date('-99999-12-20 00:00:00')
	check_invalid_date('99999-12-20 00:00:00')

	check_invalid_date('2008-00-20 00:00:00')
	check_invalid_date('2008-25-20 00:00:00')

	check_invalid_date('2008-12-00 00:00:00')
	check_invalid_date('2008-12-32 00:00:00')

	check_invalid_date('2008-12-01 30:00:00')
	check_invalid_date('2008-12-01 00:60:00')
	check_invalid_date('2008-12-01 00:01:60')
}

fn test_parse_rfc3339() {
	pairs := [
		['2015-01-06T15:47:32.080254511Z', '2015-01-06 15:47:32.080254'],
		['2015-01-06T15:47:32.072697474Z', '2015-01-06 15:47:32.072697'],
		['2015-01-06T15:47:32.1234Z', '2015-01-06 15:47:32.123400'],
		['2015-01-06T15:47:32.001234Z', '2015-01-06 15:47:32.001234'],
		['2015-01-06T15:47:32Z', '2015-01-06 15:47:32.000000'],
		['2015-01-06T15:47:32+00:00', '2015-01-06 15:47:32.000000'],
		['2015-01-06T15:47:32-00:00', '2015-01-06 15:47:32.000000'],
		['2015-01-06T15:47:32-01:00', '2015-01-06 16:47:32.000000'],
		['2015-01-06T15:47:32+01:00', '2015-01-06 14:47:32.000000'],
		['2015-01-06T15:47:32-01:10', '2015-01-06 16:57:32.000000'],
		['2015-01-06T15:47:32+01:10', '2015-01-06 14:37:32.000000'],
		['2015-01-06T15:47:32.1234-00:00', '2015-01-06 15:47:32.123400'],
		['2015-01-06T15:47:32.1234+01:00', '2015-01-06 14:47:32.123400'],
		['2015-01-06T15:47:32.1234-01:00', '2015-01-06 16:47:32.123400'],
		['2015-01-06T22:59:59-00:10', '2015-01-06 23:09:59.000000'],
		['1979-05-27T07:32:00-08:00', '1979-05-27 15:32:00.000000'],
		['2024-10-19T22:47:08-00:00', '2024-10-19 22:47:08.000000'],
		['2024-10-19T22:47:08.9+00:00', '2024-10-19 22:47:08.900000'],
		['2024-10-20T01:47:08+03:00', '2024-10-19 22:47:08.000000'],
		['2024-10-20T01:47:08.981+03:00', '2024-10-19 22:47:08.981000'],
		['1979-05-27t07:32:00z', '1979-05-27 07:32:00.000000'],
		['1979-05-27 07:32:00Z', '1979-05-27 07:32:00.000000'],
		['1979-05-27T00:32:00.999999Z', '1979-05-27 00:32:00.999999'],
	]
	for pair in pairs {
		input, expected := pair[0], pair[1]
		res := time.parse_rfc3339(input) or {
			assert false, '>>> failing input: ${input} | err: ${err}'
			return
		}
		// the calendar fields keep the wall clock as written, `expected` is the UTC instant
		assert res.format_ss() == input[..10] + ' ' + input[11..19]
		output := res.local_to_utc().format_ss_micro()
		assert expected == output
	}
	assert invalid_rfc3339('22:47:08Z') == 'missing date part of RFC 3339'
	assert invalid_rfc3339('01:47:08.981+03:00') == 'missing date part of RFC 3339'
	assert invalid_rfc3339('2006-01-00T00:00:00Z') == 'date error: invalid day 0'
	assert invalid_rfc3339('2006-01-32T00:00:00Z') == 'date error: invalid day 32'
	assert invalid_rfc3339('2006-01-88T00:00:00Z') == 'date error: invalid day 88'
	assert invalid_rfc3339('2006-00-01T00:00:00Z') == 'date error: invalid month 0'
	assert invalid_rfc3339('2006-13-01T00:00:00Z') == 'date error: invalid month 13'
	assert invalid_rfc3339('2006-77-01T00:00:00Z') == 'date error: invalid month 77'
	assert invalid_rfc3339('2006-01-01T24:47:08Z') == 'invalid hour: 24'
	assert invalid_rfc3339('2006-01-01T99:47:08Z') == 'invalid hour: 99'
	assert invalid_rfc3339('2006-01-01T23:60:08Z') == 'invalid minute: 60'
	assert invalid_rfc3339('2006-01-01T23:99:08Z') == 'invalid minute: 99'
	assert invalid_rfc3339('2006-01-01T23:59:60Z') == 'invalid second: 60'
	assert invalid_rfc3339('2006-01-01T23:59:99Z') == 'invalid second: 99'
	assert invalid_rfc3339('1979-05-27X07:32:00Z') == 'invalid date-time separator:X'
	assert invalid_rfc3339('1979-05-27T07:32:00') == 'timezone error: datetime string is too short'
	assert invalid_rfc3339('1979-05-27') == 'date-time too short to parse'
	assert invalid_rfc3339('1979-05-27T00:32:00.999999') == 'timezone error: expected "Z" or "z" or "+" or "-" in position 26, not "9"'
	assert invalid_rfc3339('1979-05-27T00:32:00.') == 'timezone error: expected "Z" or "z" at the end of the string'
}

fn test_parse_rfc3339_offset() {
	pairs := [
		['2024-01-15T14:00:00+01:35', '2024-01-15 12:25:00'],
		['2024-01-15T14:10:00+01:40', '2024-01-15 12:30:00'],
		['2024-01-15T14:00:00+10:55', '2024-01-15 03:05:00'],
	]
	for pair in pairs {
		input, expected := pair[0], pair[1]
		res := time.parse_rfc3339(input)!
		assert res.str() == input[..10] + ' ' + input[11..19]
		assert res.local_to_utc().str() == expected
	}
}

// https://github.com/vlang/v/issues/28820
fn test_parse_rfc3339_keeps_negative_utc_offset() {
	t := time.parse_rfc3339('2024-07-15T18:30:45-05:00')!
	assert t.year == 2024 && t.month == 7 && t.day == 15
	assert t.hour == 18 && t.minute == 30 && t.second == 45 && t.nanosecond == 0
	assert t.str() == '2024-07-15 18:30:45'
	zone := t.zone()!
	assert zone.offset == -18_000
	assert zone.name == ''
	assert !zone.is_dst
	assert t.location() != none
	assert !t.is_utc()
	assert !t.is_local
	// the absolute instant is the same as before, when the result was converted to UTC
	assert t.unix() == 1_721_086_245
	assert t.local_unix() == 1_721_086_245 - 18_000
	assert t.format_rfc3339() == '2024-07-15T23:30:45.000Z'
	assert t.local_to_utc() == time.parse_rfc3339('2024-07-15T23:30:45Z')!
	assert t.local_to_utc().str() == '2024-07-15 23:30:45'
	assert t.custom_format('YYYY-MM-DDTHH:mm:ssZZZ') == '2024-07-15T18:30:45-05:00'
	// arithmetic keeps the fixed offset
	later := t.add(7 * time.hour)
	assert later.str() == '2024-07-16 01:30:45'
	assert later.zone()!.offset == -18_000
	assert later.unix() == t.unix() + 7 * 3600
}

fn test_parse_rfc3339_keeps_positive_utc_offset() {
	t := time.parse_rfc3339('2024-01-01T01:15:30.123456+05:30')!
	assert t.format_ss_micro() == '2024-01-01 01:15:30.123456'
	assert t.zone()!.offset == 19_800
	assert t.unix() == time.parse_rfc3339('2023-12-31T19:45:30Z')!.unix()
	assert t.format_rfc3339_micro() == '2023-12-31T19:45:30.123456Z'
	assert t.custom_format('YYYY-MM-DDTHH:mm:ssZZZ') == '2024-01-01T01:15:30+05:30'
}

fn test_parse_rfc3339_utc_inputs_have_no_location() {
	for input in ['2024-07-15T23:30:45Z', '2024-07-15t23:30:45z', '2024-07-15T23:30:45+00:00',
		'2024-07-15T23:30:45-00:00'] {
		t := time.parse_rfc3339(input)!
		assert t.location() == none, input
		assert t.is_utc(), input
		assert t.str() == '2024-07-15 23:30:45', input
		assert t.unix() == 1_721_086_245, input
		assert t == time.unix(1_721_086_245), input
		if zone := t.zone() {
			assert false, '${input} should have no zone, got: ${zone}'
		}
	}
}

fn test_parse_rfc3339_equality_with_offsets() {
	west := time.parse_rfc3339('2024-07-15T18:30:45-05:00')!
	east := time.parse_rfc3339('2024-07-16T05:00:45+05:30')!
	utc := time.parse_rfc3339('2024-07-15T23:30:45Z')!
	// times with an offset are equal when they are the same instant, whatever their offsets
	assert west == east
	assert west - east == 0
	assert !(west < east) && !(east < west)
	assert west < time.parse_rfc3339('2024-07-15T18:30:46-05:00')!
	// like other zoned times (see `Time.in`), they never compare `==` to plain UTC times;
	// compare their `unix()` values or their `local_to_utc()` instead
	assert west != utc
	assert west - utc == 0
	assert west.unix() == utc.unix()
	assert west.local_to_utc() == utc
	assert east.local_to_utc() == utc
}

fn test_parse_iso8601_fraction_and_zone_boundaries() ! {
	for zone in ['Z', '+05:30', '-04:00', '+05'] {
		full := time.parse_iso8601('2024-01-01T10:00:00.123456789' + zone)!
		long := time.parse_iso8601('2024-01-01T10:00:00.1234567891' + zone)!
		assert long.unix() == full.unix()
		assert long.nanosecond == 123456789
	}
	for zone in ['Zjunk', 'ZZ', '+05:30junk', '-03:001', '+05junk', '+1:234', '+01: 2'] {
		for base in ['2024-01-01T10:00:00', '2024-01-01T10:00:00.125'] {
			if _ := time.parse_iso8601(base + zone) {
				assert false, base + zone
			}
		}
	}
}

fn test_parse_iso8601_hour_only_offset() ! {
	for base in ['2024-06-01T10:10:10', '2024-06-01T10:10:10.123456789'] {
		for offset in ['+05', '-05', '+23', '-23', '+00', '-00'] {
			short := time.parse_iso8601(base + offset)!
			full := time.parse_iso8601(base + offset + ':00')!
			assert short.unix() == full.unix()
			assert short.nanosecond == full.nanosecond
			assert short.hour == full.hour
			assert short.is_utc() == full.is_utc()
			if !short.is_utc() {
				assert short.zone()!.offset == full.zone()!.offset
			}
		}
		for invalid in ['+5', '-24', '+05:', '+0500', '+05junk', '+05+05', '-05+01'] {
			if _ := time.parse_iso8601(base + invalid) {
				assert false, base + invalid
			}
		}
	}
}

fn test_parse_iso8601_keeps_utc_offset() {
	t := time.parse_iso8601('2024-07-15T18:30:45.123456-05:00')!
	assert t.format_ss_micro() == '2024-07-15 18:30:45.123456'
	assert t.zone()!.offset == -18_000
	assert t.unix() == 1_721_086_245
	assert t.format_rfc3339_micro() == '2024-07-15T23:30:45.123456Z'
	assert t == time.parse_rfc3339('2024-07-15T18:30:45.123456-05:00')!

	p := time.parse_iso8601('2020-06-05T15:38:06+02:00')!
	assert p.str() == '2020-06-05 15:38:06'
	assert p.zone()!.offset == 7_200
	assert p.local_to_utc().str() == '2020-06-05 13:38:06'

	for input in ['2020-06-05T15:38:06Z', '2020-06-05T15:38:06.015959+00:00',
		'2020-06-05T15:38:06.015959-00:00'] {
		u := time.parse_iso8601(input)!
		assert u.location() == none, input
		assert u.is_utc(), input
		assert u.str() == '2020-06-05 15:38:06', input
	}
}

fn test_parse_rfc2616() {
	mut r := time.parse_rfc2616('Wed, 06 Nov 2024 08:49:37 GMT')!
	assert r.unix() == 1730882977

	r = time.parse_rfc2616('Wednesday, 06-Nov-24 08:49:37 GMT')!
	assert r.unix() == 1730882977

	r = time.parse_rfc2616('Wed Nov 6 08:49:37 2024')!
	assert r.unix() == 1730882977

	r = time.parse_rfc2616('Thu, 19 Feb 2026 11:07:09 GMT')!
	assert r.unix() == 1771499229

	r = time.parse_rfc2616('Tuesday, 19-Feb-26 11:07:09 GMT')!
	assert r.unix() == 1771499229

	r = time.parse_rfc2616('Thu Feb 19 11:07:09 2026')!
	assert r.unix() == 1771499229

	// This should map to 1994, not 2094.
	r = time.parse_rfc2616('Tuesday, 06-Nov-94 11:07:09 GMT')!
	assert r.unix() == 784120029

	// This should map to 2020, not 1920.
	r = time.parse_rfc2616('Friday, 06-Nov-20 08:49:37 GMT')!
	assert r.unix() == 1604652577
}

fn test_parse_http_header_string() {
	t := time.now()
	header := t.http_header_string()
	back_time := time.parse_http_header_string(header)!
	assert t.str() == back_time.str()
}

fn test_ad_second_to_parse_result_in_2001() {
	now_tm := time.parse('2001-01-01 04:00:00')!
	future_tm := now_tm.add_seconds(60)
	assert future_tm.str() == '2001-01-01 04:01:00'
	assert now_tm.unix() < future_tm.unix()
}

fn test_ad_second_to_parse_result_pre_2001() {
	now_tm := time.parse('2000-01-01 04:00:00')!
	future_tm := now_tm.add_seconds(60)
	assert future_tm.str() == '2000-01-01 04:01:00'
	assert now_tm.unix() < future_tm.unix()
}

fn test_parse_format() {
	mut s := '2018-01-27 12:48:34'
	mut t := time.parse_format(s, 'YYYY-MM-DD HH:mm:ss') or {
		assert false, '> failing format: ${s} | err: ${err}'
		return
	}
	assert t.year == 2018 && t.month == 1 && t.day == 27 && t.hour == 12 && t.minute == 48
		&& t.second == 34

	s = '2018-November-27 12:48:20'
	t = time.parse_format(s, 'YYYY-MMMM-DD HH:mm:ss') or {
		assert false, '> failing format: ${s} | err: ${err}'
		return
	}
	assert t.year == 2018 && t.month == 11 && t.day == 27 && t.hour == 12 && t.minute == 48
		&& t.second == 20

	s = '18-1-2 0:8:2'
	t = time.parse_format(s, 'YY-M-D H:m:s') or {
		assert false, '> failing format: ${s} | err: ${err}'
		return
	}
	assert t.year == 2018 && t.month == 1 && t.day == 2 && t.hour == 0 && t.minute == 8
		&& t.second == 2

	// This should always fail, because we test if M and D allow for a 01 value which they shouldn't
	s = '2018-01-02 1:8:2'
	t = time.parse_format(s, 'YYYY-M-D H:m:s') or { return }

	assert false, '> failing for datetime: ${s}, the datetime string should not have passed the format "YYYY-M-D H:m:s"'
}

fn test_parse_rejects_feb_30() {
	time.parse('2024-02-30 10:00:00') or {
		assert err.msg().contains('day must be between 1 and 29')
		return
	}
	assert false, 'February 30th should not parse'
}

fn test_parse_rejects_feb_29_in_non_leap_year() {
	time.parse('2023-02-29 10:00:00') or {
		assert err.msg().contains('day must be between 1 and 28')
		return
	}
	assert false, 'February 29th 2023 should not parse'
}

fn test_parse_rejects_feb_30_in_leap_year_with_correct_message() {
	time.parse_format('2024-02-30', 'YYYY-MM-DD') or {
		assert err.msg().contains('February has only 29 days in the given year')
		return
	}
	assert false, 'February 30th 2024 should not parse'
}

fn test_parse_rejects_april_31() {
	time.parse('2024-04-31 10:00:00') or {
		assert err.msg().contains('day must be between 1 and 30')
		return
	}
	assert false, 'April 31st should not parse'
}

fn test_parse_rfc3339_rejects_day_past_end_of_month() {
	time.parse_rfc3339('2024-02-30T10:00:00Z') or { return }
	assert false, 'February 30th should not parse'
}

fn test_parse_rfc3339_rejects_april_31_with_offset() {
	time.parse_rfc3339('2024-04-31T10:00:00+01:00') or { return }
	assert false, 'April 31st should not parse'
}

fn test_parse_iso8601_rejects_day_past_end_of_month() {
	time.parse_iso8601('2024-02-30T10:00:00Z') or { return }
	assert false, 'February 30th should not parse'
}

fn test_parse_rfc2822_rejects_day_past_end_of_month() {
	time.parse_rfc2822('Thu, 30 Feb 2024 10:00:00 +0100') or { return }
	assert false, 'February 30th should not parse'
}

fn test_parse_accepts_last_day_of_month() {
	assert time.parse('2024-02-29 10:00:00')!.day == 29
	assert time.parse_rfc3339('2024-04-30T10:00:00Z')!.day == 30
}

fn test_parse_rfc2822_applies_the_zone() {
	utc := time.parse_rfc2822('Sun, 01 Nov 2026 12:00:00 +0000')!
	assert utc.unix() == 1793534400
	for zone, offset in {
		'+0100': 3600
		'-0500': -18000
		'+0530': 19800
		'-0000': 0
		'GMT':   0
		'UT':    0
		'EST':   -18000
		'pdt':   -25200
		'Z':     0
		'a':     0
	} {
		t := time.parse_rfc2822('Sun, 01 Nov 2026 12:00:00 ${zone}')!
		assert t.unix() == 1793534400 - offset, zone
		assert t.hour == 12, zone
	}
	// The same instant as parse_rfc3339 gives.
	assert time.parse_rfc2822('Sun, 01 Nov 2026 12:00:00 +0100')!.unix() == time.parse_rfc3339('2026-11-01T12:00:00+01:00')!.unix()
}

fn test_parse_rfc2822_accepts_the_optional_forms() {
	expected := i64(1793530800) // 2026-11-01 11:00:00 UTC
	for s in [
		'01 Nov 2026 12:00:00 +0100',
		'Sun, 01 Nov 2026 12:00 +0100',
		'sun, 01 nov 2026 12:00:00 +0100',
		'SUN, 1 NOV 2026 12:00:00 +0100',
		'Sun,01 Nov 2026 12:00:00 +0100',
		'Sun, 01  Nov\t2026 12:00:00 +0100',
		'Sun, 01 Nov 2026 12:00:00 +0100 (CET)',
		'Sun, 01 Nov 2026 12:00:00 +0100(CET)',
		'Sun, 01 Nov 2026 12:00:00 +0100 (Central (European) Time) (CET)',
		r'Sun, 01 Nov 2026 12:00:00 +0100 (a \) b)',
		r'Sun, 01 Nov 2026 12:00:00 +0100 (a \( b)',
		r'Sun, 01 Nov 2026 12:00:00 +0100 (a \\)',
		'Sun, 01 Nov 26 12:00:00 +0100',
		'Sun, 01 Nov 126 12:00:00 +0100',
	] {
		t := time.parse_rfc2822(s) or {
			assert false, '`${s}`: ${err}'
			return
		}
		assert t.unix() == expected, s
	}
	assert time.parse_rfc2822('Thu, 01 Jan 70 00:00:00 +0000')!.year == 1970
	// Without a zone, the time is read as UTC.
	assert time.parse_rfc2822('Sun, 01 Nov 2026 11:00:00')!.unix() == expected
}

fn test_parse_rfc2822_rejects_invalid_dates() {
	for s in [
		'Mon, 01 Nov 2026 12:00:00 +0000', // 2026-11-01 is a Sunday
		'Abc, 01 Nov 2026 12:00:00 +0000',
		'Sun, 01 Nov 2026 12:00:00 +01',
		'Sun, 01 Nov 2026 12:00:00 +0160',
		'Sun, 01 Nov 2026 12:00:00 CET',
		'Sun, 01 Nov 2026 12:00:00 J',
		'Sun, 01 Nov 2026 12:00:00 +0100 extra',
		'Sun, 01 Nov 2026 12:00:00 +0100 (CET) extra (CET)',
		'Sun, 01 Nov 2026 12:00:00 +0100 CET)',
		r'Sun, 01 Nov 2026 12:00:00 +0100 (CET\)',
		'01 Nov 1888 12:00:00 +0000',
		'00 Nov 2026 12:00:00 +0000',
		'0 Nov 2026 12:00:00 +0000',
		'32 Oct 2026 12:00:00 +0000',
		'Sun, 01 Nov 2026 12:00:60 +0000',
		'Sun, 01 Nov 2026 24:00:00 +0000',
		'Sun, 01 Nov 2026 12:60:00 +0000',
		'Sun, 01 Nov 2026 12:00:0 +0000',
		'Sun, 01 Nov 2026 12 +0000',
		'Sun, 001 Nov 2026 12:00:00 +0000',
		'Sun, 01 November 2026 12:00:00 +0000',
		'Sun, 01 Nov 2026',
	] {
		if t := time.parse_rfc2822(s) {
			assert false, '`${s}` parsed as ${t}'
		}
	}
}

const invalid_iso8601_offsets = ['+24:00', '-24:00', '+00:60', '-00:60', '+23:60', '-23:60', '+99:99',
	'-99:99', '+-1:00', '+01:-1']!
const offset_test_clocks = ['00:00:00', '00:00:00.123456']!

fn test_parse_iso8601_rejects_out_of_range_offsets() {
	for offset in invalid_iso8601_offsets {
		for clock in offset_test_clocks {
			input := '2020-01-02T${clock}${offset}'
			if value := time.parse_iso8601(input) {
				assert false, 'accepted ${input} as ${value}'
			}
		}
	}
}

const invalid_rfc3339_offsets = ['+24:00', '-24:00', '+00:60', '-00:60', '+23:60', '-23:60', '+99:99',
	'-99:99']!

fn test_parse_rfc3339_rejects_out_of_range_offsets() {
	for offset in invalid_rfc3339_offsets {
		for clock in offset_test_clocks {
			input := '2020-01-02T${clock}${offset}'
			if value := time.parse_rfc3339(input) {
				assert false, 'accepted ${input} as ${value}'
			}
		}
	}
}

const boundary_offset_minutes = [0, 1, 59, 60, 23 * 60, 23 * 60 + 59]!
const offset_signs = ['+', '-']!

fn test_parse_timezone_boundaries_preserve_instant() ! {
	wall := time.parse_rfc3339('2020-01-02T00:00:00Z')!
	for minutes in boundary_offset_minutes {
		for sign in offset_signs {
			hours := minutes / 60
			remaining := minutes % 60
			input := '2020-01-02T00:00:00${sign}${hours:02}:${remaining:02}'
			offset := if sign == '-' { -minutes * 60 } else { minutes * 60 }
			for parsed in [time.parse_iso8601(input)!, time.parse_rfc3339(input)!] {
				assert parsed.unix() == wall.unix() - offset
				assert parsed.year == 2020 && parsed.month == 1 && parsed.day == 2
				assert parsed.hour == 0 && parsed.minute == 0 && parsed.second == 0
				if offset != 0 {
					assert parsed.zone()!.offset == offset
				}
			}
		}
	}
}

const fractional_second_offsets = ['+01:00', '-01:00', '+00:00', 'Z']!

fn test_parse_iso8601_scales_a_fraction_before_an_offset() {
	for fraction, nanosecond in {
		'5':         500_000_000
		'05':        50_000_000
		'123':       123_000_000
		'123456':    123_456_000
		'123456789': 123_456_789
	} {
		for offset in fractional_second_offsets {
			s := '2024-01-15T10:00:00.${fraction}${offset}'
			t := time.parse_iso8601(s)!
			assert t.nanosecond == nanosecond, s
			rfc := time.parse_rfc3339(s)!
			assert t.unix() == rfc.unix(), s
			assert t.nanosecond == rfc.nanosecond, s
		}
	}
}

const malformed_rfc3339_dates = ['1795606-12T18:43:12Z', '0449-10316T08:58:03Z', '1668 12-30T08:29:19Z',
	'2024/01/15T10:00:00Z', '20240115T10:00:00+01:00', 'abcd-ef-ghT10:00:00Z']!

// A date that does not have the `YYYY-MM-DD` shape is an error, not 0000-01-01.
fn test_parse_rfc3339_rejects_a_malformed_date() {
	for s in malformed_rfc3339_dates {
		if t := time.parse_rfc3339(s) {
			assert false, '`${s}` should be rejected, got ${t.unix()}'
		}
	}
}

fn test_parse_rfc3339_still_parses_valid_date_times() {
	assert time.parse_rfc3339('2024-01-15T10:00:00Z')!.unix() == 1705312800
	assert time.parse_rfc3339('2024-01-15 10:00:00.5+01:00')!.unix() == 1705309200
	assert time.parse_rfc3339('2024-01-15t10:00:00z')!.unix() == 1705312800
}

const malformed_rfc3339_suffixes = ['2024-01-15T10:00:00ZZ', '2024-01-15T10:00:00.Z',
	'2024-01-15T10:00:00+24:Z', '2024-01-15T10:00:00+05:6 ', '2024-01-15T10:00:00+05:30Z',
	'2024-01-15T10:00:00Z00:00', '2024-01-15T10:00:00+0:30', '2024-01-15T10:00:00+5a:30',
	'2024-01-15T10:00:00.5+0530', '2024-01-15T10:00:00.', '2024-01-15T10:00:00-58:00',
	'2024-01-15T10:00:00+05:60']!

// The zone suffix must be exactly `Z`, `z`, `+hh:mm` or `-hh:mm`, after an
// optional fraction of at least one digit.
fn test_parse_rfc3339_rejects_a_malformed_offset() {
	for s in malformed_rfc3339_suffixes {
		if t := time.parse_rfc3339(s) {
			assert false, '`${s}` should be rejected, got ${t.unix()}'
		}
	}
}

fn test_parse_rfc3339_still_parses_valid_offsets() {
	assert time.parse_rfc3339('2024-01-15T10:00:00Z')!.unix() == 1705312800
	assert time.parse_rfc3339('2024-01-15T10:00:00z')!.unix() == 1705312800
	assert time.parse_rfc3339('2024-01-15T10:00:00+00:00')!.unix() == 1705312800
	assert time.parse_rfc3339('2024-01-15T10:00:00-00:00')!.unix() == 1705312800
	assert time.parse_rfc3339('2024-01-15T10:00:00+23:59')!.unix() == 1705226460
	assert time.parse_rfc3339('2024-01-15T10:00:00-05:30')!.unix() == 1705332600
	assert time.parse_rfc3339('2024-01-15T10:00:00.5Z')!.unix() == 1705312800
	assert time.parse_rfc3339('2024-01-15T10:00:00.123456789+05:30')!.unix() == 1705293000
}

// The dates before the year 1 are in the proleptic Gregorian calendar, where the year 0 is
// 1 BC, and a leap year. A 400 year cycle of that calendar (146097 days) starts on March 1st
// of a year that is a multiple of 400.
// The expected dates below come from a walk back from 1970-01-01, one day at a time,
// with the leap year rule, and not from the other conversions of the time module.

// cycle_boundary_days has [days after 1970-01-01, year, month, day], from the latest day
// to the earliest one.
const cycle_boundary_days = [
	[-719162, 1, 1, 1],
	[-719163, 0, 12, 31],
	[-719467, 0, 3, 2],
	[-719468, 0, 3, 1],
	[-719469, 0, 2, 29],
	[-719470, 0, 2, 28],
	[-719528, 0, 1, 1],
	[-719529, -1, 12, 31],
	[-865563, -400, 3, 3],
	[-865564, -400, 3, 2],
	[-865565, -400, 3, 1],
	[-865566, -400, 2, 29],
	[-865567, -400, 2, 28],
	[-1011660, -800, 3, 3],
	[-1011661, -800, 3, 2],
	[-1011662, -800, 3, 1],
	[-1011663, -800, 2, 29],
	[-1011664, -800, 2, 28],
	[-1157757, -1200, 3, 3],
	[-1157758, -1200, 3, 2],
	[-1157759, -1200, 3, 1],
	[-1157760, -1200, 2, 29],
	[-1157761, -1200, 2, 28],
]

// is_leap is the Gregorian leap year rule, which holds for the years below 1 too.
fn is_leap(year int) bool {
	return year % 4 == 0 && (year % 100 != 0 || year % 400 == 0)
}

// CalendarDay is a date, and its number of days after 1970-01-01.
struct CalendarDay {
mut:
	number int
	year   int = 1970
	month  int = 1
	day    int = 1
}

// step_back moves `c` to the previous day.
fn (mut c CalendarDay) step_back() {
	c.number--
	c.day--
	if c.day > 0 {
		return
	}
	c.month--
	if c.month == 0 {
		c.month = 12
		c.year--
	}
	c.day = match c.month {
		2 {
			if is_leap(c.year) { 29 } else { 28 }
		}
		4, 6, 9, 11 {
			30
		}
		else {
			31
		}
	}
}

fn test_date_from_days_after_unix_epoch_at_the_400_year_cycle_boundaries() {
	for p in cycle_boundary_days {
		t := time.date_from_days_after_unix_epoch(p[0])
		assert [t.year, t.month, t.day] == p[1..], 'day ${p[0]}'
	}
}

fn test_unix_at_the_400_year_cycle_boundaries() {
	for p in cycle_boundary_days {
		midnight := i64(p[0]) * time.seconds_per_day
		first := time.unix(midnight)
		assert [first.year, first.month, first.day] == p[1..], 'unix ${midnight}'
		assert [first.hour, first.minute, first.second] == [0, 0, 0], 'unix ${midnight}'
		assert first.unix() == midnight
		last := time.unix(midnight + 86399)
		assert [last.year, last.month, last.day] == p[1..], 'unix ${midnight + 86399}'
		assert [last.hour, last.minute, last.second] == [23, 59, 59], 'unix ${midnight + 86399}'
		assert last.unix() == midnight + 86399
		// the same instant, in milliseconds and in microseconds
		milli := time.unix_milli(midnight * 1_000)
		assert [milli.year, milli.month, milli.day] == p[1..], 'unix_milli of ${midnight} s'
		micro := time.unix_micro(midnight * 1_000_000)
		assert [micro.year, micro.month, micro.day] == p[1..], 'unix_micro of ${midnight} s'
	}
}

fn test_date_from_days_after_unix_epoch_for_every_day_back_to_the_year_minus_1300() {
	mut c := CalendarDay{}
	mut boundaries := 0
	for c.year >= -1300 {
		t := time.date_from_days_after_unix_epoch(c.number)
		assert t.year == c.year && t.month == c.month && t.day == c.day, 'day ${c.number} is ${c.year}-${c.month}-${c.day}, got ${t.year}-${t.month}-${t.day}'
		// the walk itself has to pass through the fixed points above
		if boundaries < cycle_boundary_days.len && cycle_boundary_days[boundaries][0] == c.number {
			assert [c.year, c.month, c.day] == cycle_boundary_days[boundaries][1..]
			boundaries++
		}
		c.step_back()
	}
	assert boundaries == cycle_boundary_days.len
	// 1970-01-01 is 1194344 days after -1301-12-31
	assert c.number == -1194344
	assert [c.year, c.month, c.day] == [-1301, 12, 31]
}

fn test_unix_round_trips_for_days_back_to_the_year_minus_1300() {
	mut c := CalendarDay{}
	for c.year >= -1300 {
		// every 37th day, and the first days of March, each at another second of the day
		if c.number % 37 == 0 || (c.month == 3 && c.day <= 3) {
			second_of_day := i64(-c.number) * 7919 % time.seconds_per_day
			seconds := i64(c.number) * time.seconds_per_day + second_of_day
			t := time.unix(seconds)
			assert t.year == c.year && t.month == c.month && t.day == c.day, 'unix ${seconds} is on ${c.year}-${c.month}-${c.day}, got ${t.year}-${t.month}-${t.day}'
			assert i64(t.hour) * 3600 + t.minute * 60 + t.second == second_of_day, 'unix ${seconds}'
			assert t.unix() == seconds
		}
		c.step_back()
	}
}

fn test_unix_far_from_1970() {
	// [unix time / 86400, year, month, day], around the starts of the 400 year cycles that are
	// 20000 cycles away from the year 0; 20000 * 146097 days do not fit 32 bits.
	far_days := [
		[i64(-2922659469), -8000000, 2, 29],
		[i64(-2922659468), -8000000, 3, 1],
		[i64(-2922659467), -8000000, 3, 2],
		[i64(2921220531), 8000000, 2, 29],
		[i64(2921220532), 8000000, 3, 1],
		[i64(2921220533), 8000000, 3, 2],
	]
	for p in far_days {
		t := time.unix(p[0] * time.seconds_per_day + 86399)
		assert [i64(t.year), t.month, t.day] == p[1..], 'day ${p[0]}'
	}
}

// A timestamp before 1970 with a sub-second part belongs to the second below it:
// the second count is rounded down, and the sub-second part is in 0 .. 999_999_999 .

struct FixedPoint {
	value      i64    // given to unix_milli, unix_micro or unix_nano
	unix       i64    // expected seconds since 1970-01-01
	nanosecond int    // expected sub-second part
	text       string // expected format_ss_nano()
}

const milli_points = [
	FixedPoint{-1, -1, 999_000_000, '1969-12-31 23:59:59.999000000'},
	FixedPoint{-999, -1, 1_000_000, '1969-12-31 23:59:59.001000000'},
	FixedPoint{-1_000, -1, 0, '1969-12-31 23:59:59.000000000'},
	FixedPoint{-1_001, -2, 999_000_000, '1969-12-31 23:59:58.999000000'},
	FixedPoint{-1_500, -2, 500_000_000, '1969-12-31 23:59:58.500000000'},
	FixedPoint{-59_999, -60, 1_000_000, '1969-12-31 23:59:00.001000000'},
	FixedPoint{-60_000, -60, 0, '1969-12-31 23:59:00.000000000'},
	FixedPoint{-60_001, -61, 999_000_000, '1969-12-31 23:58:59.999000000'},
	FixedPoint{-86_399_999, -86_400, 1_000_000, '1969-12-31 00:00:00.001000000'},
	FixedPoint{-86_400_000, -86_400, 0, '1969-12-31 00:00:00.000000000'},
	FixedPoint{-86_400_001, -86_401, 999_000_000, '1969-12-30 23:59:59.999000000'},
	FixedPoint{0, 0, 0, '1970-01-01 00:00:00.000000000'},
	FixedPoint{1, 0, 1_000_000, '1970-01-01 00:00:00.001000000'},
	FixedPoint{999, 0, 999_000_000, '1970-01-01 00:00:00.999000000'},
	FixedPoint{1_000, 1, 0, '1970-01-01 00:00:01.000000000'},
	FixedPoint{1_001, 1, 1_000_000, '1970-01-01 00:00:01.001000000'},
	FixedPoint{1_500, 1, 500_000_000, '1970-01-01 00:00:01.500000000'},
	FixedPoint{59_999, 59, 999_000_000, '1970-01-01 00:00:59.999000000'},
	FixedPoint{60_000, 60, 0, '1970-01-01 00:01:00.000000000'},
	FixedPoint{60_001, 60, 1_000_000, '1970-01-01 00:01:00.001000000'},
	FixedPoint{86_399_999, 86_399, 999_000_000, '1970-01-01 23:59:59.999000000'},
	FixedPoint{86_400_000, 86_400, 0, '1970-01-02 00:00:00.000000000'},
	FixedPoint{86_400_001, 86_400, 1_000_000, '1970-01-02 00:00:00.001000000'},
]

const micro_points = [
	FixedPoint{-1, -1, 999_999_000, '1969-12-31 23:59:59.999999000'},
	FixedPoint{-999, -1, 999_001_000, '1969-12-31 23:59:59.999001000'},
	FixedPoint{-1_000, -1, 999_000_000, '1969-12-31 23:59:59.999000000'},
	FixedPoint{-1_001, -1, 998_999_000, '1969-12-31 23:59:59.998999000'},
	FixedPoint{-1_500, -1, 998_500_000, '1969-12-31 23:59:59.998500000'},
	FixedPoint{-999_999, -1, 1_000, '1969-12-31 23:59:59.000001000'},
	FixedPoint{-1_000_000, -1, 0, '1969-12-31 23:59:59.000000000'},
	FixedPoint{-1_000_001, -2, 999_999_000, '1969-12-31 23:59:58.999999000'},
	FixedPoint{-59_999_999, -60, 1_000, '1969-12-31 23:59:00.000001000'},
	FixedPoint{-60_000_000, -60, 0, '1969-12-31 23:59:00.000000000'},
	FixedPoint{-60_000_001, -61, 999_999_000, '1969-12-31 23:58:59.999999000'},
	FixedPoint{-86_399_999_999, -86_400, 1_000, '1969-12-31 00:00:00.000001000'},
	FixedPoint{-86_400_000_000, -86_400, 0, '1969-12-31 00:00:00.000000000'},
	FixedPoint{-86_400_000_001, -86_401, 999_999_000, '1969-12-30 23:59:59.999999000'},
	FixedPoint{1, 0, 1_000, '1970-01-01 00:00:00.000001000'},
	FixedPoint{999, 0, 999_000, '1970-01-01 00:00:00.000999000'},
	FixedPoint{1_000, 0, 1_000_000, '1970-01-01 00:00:00.001000000'},
	FixedPoint{1_001, 0, 1_001_000, '1970-01-01 00:00:00.001001000'},
	FixedPoint{1_500, 0, 1_500_000, '1970-01-01 00:00:00.001500000'},
	FixedPoint{999_999, 0, 999_999_000, '1970-01-01 00:00:00.999999000'},
	FixedPoint{1_000_000, 1, 0, '1970-01-01 00:00:01.000000000'},
	FixedPoint{1_000_001, 1, 1_000, '1970-01-01 00:00:01.000001000'},
	FixedPoint{59_999_999, 59, 999_999_000, '1970-01-01 00:00:59.999999000'},
	FixedPoint{60_000_000, 60, 0, '1970-01-01 00:01:00.000000000'},
	FixedPoint{60_000_001, 60, 1_000, '1970-01-01 00:01:00.000001000'},
	FixedPoint{86_399_999_999, 86_399, 999_999_000, '1970-01-01 23:59:59.999999000'},
	FixedPoint{86_400_000_000, 86_400, 0, '1970-01-02 00:00:00.000000000'},
	FixedPoint{86_400_000_001, 86_400, 1_000, '1970-01-02 00:00:00.000001000'},
]

const nano_points = [
	FixedPoint{-1, -1, 999_999_999, '1969-12-31 23:59:59.999999999'},
	FixedPoint{-999, -1, 999_999_001, '1969-12-31 23:59:59.999999001'},
	FixedPoint{-1_000, -1, 999_999_000, '1969-12-31 23:59:59.999999000'},
	FixedPoint{-1_001, -1, 999_998_999, '1969-12-31 23:59:59.999998999'},
	FixedPoint{-1_500, -1, 999_998_500, '1969-12-31 23:59:59.999998500'},
	FixedPoint{-999_999_999, -1, 1, '1969-12-31 23:59:59.000000001'},
	FixedPoint{-1_000_000_000, -1, 0, '1969-12-31 23:59:59.000000000'},
	FixedPoint{-1_000_000_001, -2, 999_999_999, '1969-12-31 23:59:58.999999999'},
	FixedPoint{-59_999_999_999, -60, 1, '1969-12-31 23:59:00.000000001'},
	FixedPoint{-60_000_000_000, -60, 0, '1969-12-31 23:59:00.000000000'},
	FixedPoint{-60_000_000_001, -61, 999_999_999, '1969-12-31 23:58:59.999999999'},
	FixedPoint{-86_399_999_999_999, -86_400, 1, '1969-12-31 00:00:00.000000001'},
	FixedPoint{-86_400_000_000_000, -86_400, 0, '1969-12-31 00:00:00.000000000'},
	FixedPoint{-86_400_000_000_001, -86_401, 999_999_999, '1969-12-30 23:59:59.999999999'},
	FixedPoint{1, 0, 1, '1970-01-01 00:00:00.000000001'},
	FixedPoint{999, 0, 999, '1970-01-01 00:00:00.000000999'},
	FixedPoint{1_000, 0, 1_000, '1970-01-01 00:00:00.000001000'},
	FixedPoint{1_001, 0, 1_001, '1970-01-01 00:00:00.000001001'},
	FixedPoint{1_500, 0, 1_500, '1970-01-01 00:00:00.000001500'},
	FixedPoint{999_999_999, 0, 999_999_999, '1970-01-01 00:00:00.999999999'},
	FixedPoint{1_000_000_000, 1, 0, '1970-01-01 00:00:01.000000000'},
	FixedPoint{1_000_000_001, 1, 1, '1970-01-01 00:00:01.000000001'},
	FixedPoint{59_999_999_999, 59, 999_999_999, '1970-01-01 00:00:59.999999999'},
	FixedPoint{60_000_000_000, 60, 0, '1970-01-01 00:01:00.000000000'},
	FixedPoint{60_000_000_001, 60, 1, '1970-01-01 00:01:00.000000001'},
	FixedPoint{86_399_999_999_999, 86_399, 999_999_999, '1970-01-01 23:59:59.999999999'},
	FixedPoint{86_400_000_000_000, 86_400, 0, '1970-01-02 00:00:00.000000000'},
	FixedPoint{86_400_000_000_001, 86_400, 1, '1970-01-02 00:00:00.000000001'},
	// the first and the last instant that a nanosecond timestamp can hold
	FixedPoint{min_i64, -9_223_372_037, 145_224_192, '1677-09-21 00:12:43.145224192'},
	FixedPoint{max_i64, 9_223_372_036, 854_775_807, '2262-04-11 23:47:16.854775807'},
]

enum Resolution {
	milli
	micro
	nano
}

const resolutions = [Resolution.milli, .micro, .nano]

fn (r Resolution) per_second() i64 {
	return match r {
		.milli { i64(1_000) }
		.micro { i64(1_000_000) }
		.nano { i64(1_000_000_000) }
	}
}

fn (r Resolution) time_of(timestamp i64) time.Time {
	return match r {
		.milli { time.unix_milli(timestamp) }
		.micro { time.unix_micro(timestamp) }
		.nano { time.unix_nano(timestamp) }
	}
}

fn (r Resolution) timestamp_of(t time.Time) i64 {
	return match r {
		.milli { t.unix_milli() }
		.micro { t.unix_micro() }
		.nano { t.unix_nano() }
	}
}

fn (r Resolution) check(points []FixedPoint) {
	for p in points {
		t := r.time_of(p.value)
		assert t.unix() == p.unix, '${r} ${p.value}'
		assert t.nanosecond == p.nanosecond, '${r} ${p.value}'
		assert t.format_ss_nano() == p.text, '${r} ${p.value}'
		assert r.timestamp_of(t) == p.value, '${r} ${p.value}'
	}
}

fn test_unix_milli_of_minus_one_is_the_last_millisecond_of_1969() {
	t := time.unix_milli(-1)
	assert t.year == 1969
	assert t.month == 12
	assert t.day == 31
	assert t.hour == 23
	assert t.minute == 59
	assert t.second == 59
	assert t.nanosecond == 999_000_000
	assert t.unix() == -1
	assert t.unix_milli() == -1
	assert t.unix_micro() == -1_000
	assert t.unix_nano() == -1_000_000
	assert t.format_ss() == '1969-12-31 23:59:59'
	assert t.format_ss_milli() == '1969-12-31 23:59:59.999'
	assert t.format_ss_micro() == '1969-12-31 23:59:59.999000'
	assert t.format_ss_nano() == '1969-12-31 23:59:59.999000000'
	assert t.format_rfc3339() == '1969-12-31T23:59:59.999Z'
	assert t.format_rfc3339_micro() == '1969-12-31T23:59:59.999000Z'
	assert t.format_rfc3339_nano() == '1969-12-31T23:59:59.999000000Z'
	assert t.get_fmt_time_str(.hhmmss24_milli) == '23:59:59.999'
}

fn test_unix_milli_fixed_points() {
	Resolution.milli.check(milli_points)
}

fn test_unix_micro_fixed_points() {
	Resolution.micro.check(micro_points)
}

fn test_unix_nano_fixed_points() {
	Resolution.nano.check(nano_points)
}

fn test_a_coarser_resolution_of_a_negative_timestamp_is_rounded_down() {
	assert time.unix_milli(-1).unix() == -1
	assert time.unix_milli(-1_001).unix() == -2
	assert time.unix_micro(-1).unix() == -1
	assert time.unix_micro(-1).unix_milli() == -1
	assert time.unix_micro(-1_000).unix_milli() == -1
	assert time.unix_micro(-1_001).unix_milli() == -2
	assert time.unix_nano(-1).unix() == -1
	assert time.unix_nano(-1).unix_milli() == -1
	assert time.unix_nano(-1).unix_micro() == -1
	assert time.unix_nano(-1_000).unix_micro() == -1
	assert time.unix_nano(-1_001).unix_micro() == -2
}

// timestamp_spread returns every timestamp of -3000 .. 3000, the ones around the second, minute,
// hour, day and year boundaries on both sides of 1970, and a pseudo-random spread over 5 years.
fn timestamp_spread(per_second i64) []i64 {
	near_epoch_count := 6_001
	boundary_seconds := [i64(1), 2, 59, 60, 61, 3_599, 3_600, 86_399, 86_400, 86_401, 31_536_000]
	deltas := [i64(-1), 0, 1]
	random_pairs := 20_000
	mut values := []i64{len: near_epoch_count + 2 * (boundary_seconds.len * deltas.len + random_pairs)}
	for i in 0 .. near_epoch_count {
		values[i] = i64(i) - 3_000
	}
	mut position := near_epoch_count
	for seconds in boundary_seconds {
		for delta in deltas {
			values[position] = seconds * per_second + delta
			values[position + 1] = -seconds * per_second + delta
			position += 2
		}
	}
	limit := u64(5 * 365 * 86_400) * u64(per_second)
	mut state := u64(0x9e3779b97f4a7c15)
	for _ in 0 .. random_pairs {
		state = state * u64(6364136223846793005) + u64(1442695040888963407)
		value := i64((state >> 11) % limit)
		values[position] = value
		values[position + 1] = -value
		position += 2
	}
	return values
}

fn test_round_trip_and_floor_over_a_spread_of_timestamps() {
	epoch := time.unix(0)
	for r in resolutions {
		per_second := r.per_second()
		to_nanoseconds := 1_000_000_000 / per_second
		for value in timestamp_spread(per_second) {
			t := r.time_of(value)
			assert r.timestamp_of(t) == value, '${r} ${value}'
			// the second count is the floor: 0 <= value - seconds * per_second < per_second
			sub_second := value - t.unix() * per_second
			assert sub_second >= 0 && sub_second < per_second, '${r} ${value}'
			assert i64(t.nanosecond) == sub_second * to_nanoseconds, '${r} ${value}'
			// Time.add reaches the same instant from the epoch, with the same fields
			added := epoch.add(value * to_nanoseconds * time.nanosecond)
			assert t == added, '${r} ${value}'
			assert t.format_ss_nano() == added.format_ss_nano(), '${r} ${value}'
		}
	}
}

fn test_round_trip_at_the_limits_of_i64() {
	for value in [min_i64, min_i64 + 1, min_i64 + 999, max_i64 - 999, max_i64 - 1, max_i64] {
		for r in resolutions {
			t := r.time_of(value)
			assert t.nanosecond >= 0 && t.nanosecond < 1_000_000_000, '${r} ${value}'
			assert r.timestamp_of(t) == value, '${r} ${value}'
		}
	}
}

struct Carry {
	epoch      i64
	sub_second int    // the microsecond or nanosecond argument
	unix       i64    // expected seconds since 1970-01-01
	nanosecond int    // expected sub-second part
	text       string // expected format_ss_nano()
}

fn test_unix_nanosecond_carries_a_nanosecond_outside_of_a_second_into_the_seconds() {
	for c in [
		Carry{0, -1, -1, 999_999_999, '1969-12-31 23:59:59.999999999'},
		Carry{0, -1_000_000_000, -1, 0, '1969-12-31 23:59:59.000000000'},
		Carry{0, -1_000_000_001, -2, 999_999_999, '1969-12-31 23:59:58.999999999'},
		Carry{0, 1_000_000_000, 1, 0, '1970-01-01 00:00:01.000000000'},
		Carry{0, 1_999_999_999, 1, 999_999_999, '1970-01-01 00:00:01.999999999'},
		Carry{10, -1, 9, 999_999_999, '1970-01-01 00:00:09.999999999'},
		Carry{-10, -1, -11, 999_999_999, '1969-12-31 23:59:49.999999999'},
		Carry{-10, 2_000_000_001, -8, 1, '1969-12-31 23:59:52.000000001'},
		Carry{86_399, 1_000_000_000, 86_400, 0, '1970-01-02 00:00:00.000000000'},
		Carry{-86_400, -1, -86_401, 999_999_999, '1969-12-30 23:59:59.999999999'},
		// a nanosecond inside of a second is kept as it is
		Carry{0, 0, 0, 0, '1970-01-01 00:00:00.000000000'},
		Carry{0, 999_999_999, 0, 999_999_999, '1970-01-01 00:00:00.999999999'},
		Carry{-1, 999_999_999, -1, 999_999_999, '1969-12-31 23:59:59.999999999'},
		Carry{-86_400, 1, -86_400, 1, '1969-12-31 00:00:00.000000001'},
	] {
		t := time.unix_nanosecond(c.epoch, c.sub_second)
		assert t.unix() == c.unix, '${c.epoch} ${c.sub_second}'
		assert t.nanosecond == c.nanosecond, '${c.epoch} ${c.sub_second}'
		assert t.format_ss_nano() == c.text, '${c.epoch} ${c.sub_second}'
	}
	assert time.unix_nanosecond(0, -1) == time.unix_nano(-1)
	assert time.unix_nanosecond(5, -1_500_000_000) == time.unix_milli(3_500)
}

fn test_unix_microsecond_carries_a_microsecond_outside_of_a_second_into_the_seconds() {
	for c in [
		Carry{0, -1, -1, 999_999_000, '1969-12-31 23:59:59.999999000'},
		Carry{0, -1_000_000, -1, 0, '1969-12-31 23:59:59.000000000'},
		Carry{0, -1_000_001, -2, 999_999_000, '1969-12-31 23:59:58.999999000'},
		Carry{0, 1_000_000, 1, 0, '1970-01-01 00:00:01.000000000'},
		Carry{0, 1_999_999, 1, 999_999_000, '1970-01-01 00:00:01.999999000'},
		Carry{10, -1, 9, 999_999_000, '1970-01-01 00:00:09.999999000'},
		Carry{-10, -1, -11, 999_999_000, '1969-12-31 23:59:49.999999000'},
		// more microseconds than fit a 32 bit count of nanoseconds
		Carry{0, 2_147_484, 2, 147_484_000, '1970-01-01 00:00:02.147484000'},
		Carry{0, 2_100_000_000, 2_100, 0, '1970-01-01 00:35:00.000000000'},
		Carry{0, -2_100_000_000, -2_100, 0, '1969-12-31 23:25:00.000000000'},
		// a microsecond inside of a second is kept as it is
		Carry{0, 0, 0, 0, '1970-01-01 00:00:00.000000000'},
		Carry{0, 999_999, 0, 999_999_000, '1970-01-01 00:00:00.999999000'},
		Carry{-1, 999_999, -1, 999_999_000, '1969-12-31 23:59:59.999999000'},
	] {
		t := time.unix_microsecond(c.epoch, c.sub_second)
		assert t.unix() == c.unix, '${c.epoch} ${c.sub_second}'
		assert t.nanosecond == c.nanosecond, '${c.epoch} ${c.sub_second}'
		assert t.format_ss_nano() == c.text, '${c.epoch} ${c.sub_second}'
	}
	assert time.unix_microsecond(0, -1) == time.unix_micro(-1)
}

fn test_unix_nanosecond_to_local_carries_a_nanosecond_outside_of_a_second() {
	// a fixed +01:00 location, which does not need the time zone database of the system
	parsed := time.parse_rfc3339('1970-01-01T00:00:00+01:00')!
	loc := parsed.location() or { panic('missing location') }
	before := loc.unix_nanosecond_to_local(0, -1)!
	assert before.unix() == -1
	assert before.nanosecond == 999_999_999
	assert before.format_ss_nano() == '1970-01-01 00:59:59.999999999'
	assert before.format_rfc3339_nano() == '1969-12-31T23:59:59.999999999Z'
	assert before == time.unix_nano(-1).in(loc)!
	after := loc.unix_nanosecond_to_local(-3_601, 1_500_000_000)!
	assert after.unix() == -3_600
	assert after.nanosecond == 500_000_000
	assert after.format_ss_nano() == '1970-01-01 00:00:00.500000000'
	in_range := loc.unix_nanosecond_to_local(-1, 999_999_999)!
	assert in_range.unix() == -1
	assert in_range.nanosecond == 999_999_999
	assert in_range == before
}
