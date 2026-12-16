import time

const time_to_test = time.Time{
	year:   1980
	month:  7
	day:    11
	hour:   21
	minute: 23
	second: 42
}

fn test_now_format() {
	t := time.now()
	u := t.unix()
	assert t.format() == time.unix(int(u)).utc_to_local().format()
}

fn test_format() {
	assert '11.07.1980 21:23' == time_to_test.get_fmt_str(.dot, .hhmm24, .ddmmyyyy)
}

fn test_hhmm() {
	assert '21:23' == time_to_test.hhmm()
}

fn test_hhmm12() {
	assert '9:23 p.m.' == time_to_test.hhmm12()
}

fn test_hhmmss() {
	assert '21:23:42' == time_to_test.hhmmss()
}

fn test_ymmdd() {
	assert '1980-07-11' == time_to_test.ymmdd()
}

fn test_ddmmy() {
	assert '11.07.1980' == time_to_test.ddmmy()
}

fn test_md() {
	assert 'Jul 11' == time_to_test.md()
}

fn test_get_fmt_time_str() {
	assert '21:23:42' == time_to_test.get_fmt_time_str(.hhmmss24)
	assert '21:23' == time_to_test.get_fmt_time_str(.hhmm24)
	assert '9:23:42 p.m.' == time_to_test.get_fmt_time_str(.hhmmss12)
	assert '9:23 p.m.' == time_to_test.get_fmt_time_str(.hhmm12)
}

fn test_get_fmt_date_str() {
	assert '11.07.1980' == time_to_test.get_fmt_date_str(.dot, .ddmmyyyy)
	assert '11/07/1980' == time_to_test.get_fmt_date_str(.slash, .ddmmyyyy)
	assert '11-07-1980' == time_to_test.get_fmt_date_str(.hyphen, .ddmmyyyy)
	assert '11 07 1980' == time_to_test.get_fmt_date_str(.space, .ddmmyyyy)
	assert '07.11.1980' == time_to_test.get_fmt_date_str(.dot, .mmddyyyy)
	assert '07/11/1980' == time_to_test.get_fmt_date_str(.slash, .mmddyyyy)
	assert '07-11-1980' == time_to_test.get_fmt_date_str(.hyphen, .mmddyyyy)
	assert '07 11 1980' == time_to_test.get_fmt_date_str(.space, .mmddyyyy)
	assert '11.07.80' == time_to_test.get_fmt_date_str(.dot, .ddmmyy)
	assert '11/07/80' == time_to_test.get_fmt_date_str(.slash, .ddmmyy)
	assert '11-07-80' == time_to_test.get_fmt_date_str(.hyphen, .ddmmyy)
	assert '11 07 80' == time_to_test.get_fmt_date_str(.space, .ddmmyy)
	assert '07.11.80' == time_to_test.get_fmt_date_str(.dot, .mmddyy)
	assert '07/11/80' == time_to_test.get_fmt_date_str(.slash, .mmddyy)
	assert '07-11-80' == time_to_test.get_fmt_date_str(.hyphen, .mmddyy)
	assert '07 11 80' == time_to_test.get_fmt_date_str(.space, .mmddyy)
	assert 'Jul 11' == time_to_test.get_fmt_date_str(.space, .mmmd)
	assert 'Jul 11' == time_to_test.get_fmt_date_str(.space, .mmmdd)
	assert 'Jul 11 80' == time_to_test.get_fmt_date_str(.space, .mmmddyy)
	assert 'Jul 11 1980' == time_to_test.get_fmt_date_str(.space, .mmmddyyyy)
	assert '1980-07-11' == time_to_test.get_fmt_date_str(.hyphen, .yyyymmdd)
	assert '80.07.11' == time_to_test.get_fmt_date_str(.dot, .yymmdd)
}

fn test_get_fmt_str() {
	// Since get_fmt_time_str and get_fmt_date_str do have comprehensive
	// tests I don't want to exaggerate here with all possible
	// combinations.
	assert '11.07.1980 21:23:42' == time_to_test.get_fmt_str(.dot, .hhmmss24, .ddmmyyyy)
}

fn test_http_header_string() {
	assert 'Fri, 11 Jul 1980 21:23:42 GMT' == time_to_test.http_header_string()
}

fn test_write_http_header() {
	// fixed array, at an offset (a cached `Date: ...\r\n` line)
	mut line := [37]u8{}
	unsafe { time_to_test.write_http_header(&line[6], 31)! }
	assert line[6..35].bytestr() == 'Fri, 11 Jul 1980 21:23:42 GMT'
	// dynamic array, at an offset
	mut buf := []u8{len: 40}
	unsafe { time_to_test.write_http_header(&buf[5], buf.len - 5)! }
	assert buf[5..34].bytestr() == 'Fri, 11 Jul 1980 21:23:42 GMT'
	// a too-small destination is refused and left untouched
	mut small := [28]u8{}
	mut refused := false
	unsafe { time_to_test.write_http_header(&small[0], small.len) or { refused = true } }
	assert refused
	for b in small {
		assert b == 0
	}
	assert time.http_date_len == 29
	// a degenerate Time (zero month) keeps smonth()'s historical '---' fallback
	mut zero_buf := []u8{}
	time.Time{}.push_to_http_header(mut zero_buf)
	assert zero_buf.bytestr().contains('---')
}

fn test_push_to_http_header() {
	mut http1_1_buffer := 'HTTP/1.1 200 OK\r\nDate: '.bytes()
	time_to_test.push_to_http_header(mut http1_1_buffer)

	assert http1_1_buffer.bytestr() == 'HTTP/1.1 200 OK\r\nDate: Fri, 11 Jul 1980 21:23:42 GMT'
}

fn test_update_http_header() {
	mut buf := [29]u8{}
	// every bucket rollover, checked against the full formatter as oracle:
	// seed, +1s, :59, minute rollover, hour rollover, day rollover, a jump
	// forward, a jump backward across years, and forward again
	seq := [i64(1735689600), 1735689601, 1735689659, 1735689660, 1735693199, 1735693200, 1735775999,
		1735776000, 1740787199, 999999999, 1000000000]
	mut last := i64(0)
	for u in seq {
		unsafe { time.update_http_header(&buf[0], 29, last, u)! }
		assert buf[..].bytestr() == time.unix(u).http_header_string(), 'mismatch at unix=${u}'
		last = u
	}
	// a too-small destination is refused
	mut refused := false
	unsafe { time.update_http_header(&buf[0], 28, last, last + 1) or { refused = true } }
	assert refused
}

fn test_parse_format_rejects_trailing_input() {
	for suffix in ['xyz', ' ', '\n', '0'] {
		time.parse_format('2024-07-15${suffix}', 'YYYY-MM-DD') or {
			assert err.msg().contains('extra text: ${suffix}')
			continue
		}
		assert false, 'trailing input ${suffix} must be rejected'
	}
}

fn test_parse_format_consumes_literals_and_complete_input() {
	t := time.parse_format('2024-07-15--', 'YYYY-MM-DD--')!
	assert t.year == 2024 && t.month == 7 && t.day == 15
	assert time.parse_format('2024', 'YYYY')!.year == 2024
	time.parse_format('2024', '') or {
		assert err.msg().contains('extra text: 2024')
		return
	}
	assert false, 'an empty format cannot consume nonempty input'
}

fn test_parse_format_day_31_defaults_to_january() {
	for format in ['D', 'DD'] {
		parsed := time.parse_format('31', format)!
		assert parsed.month == 1 && parsed.day == 31
	}
	parsed := time.parse_format('2024 31', 'YYYY DD')!
	assert parsed.year == 2024 && parsed.month == 1 && parsed.day == 31
}

fn test_parse_format_day_31_rejects_explicit_short_months() {
	for month in [2, 4, 6, 9, 11] {
		time.parse_format('2024-${month:02}-31', 'YYYY-MM-DD') or { continue }
		assert false, 'month ${month} does not have 31 days'
	}
	for month in [1, 3, 5, 7, 8, 10, 12] {
		assert time.parse_format('2024-${month:02}-31', 'YYYY-MM-DD')!.day == 31
	}
}

fn test_parse_format_preserves_february_validation() {
	assert time.parse_format('2024-02-29', 'YYYY-MM-DD')!.day == 29
	time.parse_format('2023-02-29', 'YYYY-MM-DD') or { return }
	assert false, 'February 29 needs a leap year'
}

fn test_parse_format_terminal_month_names() {
	for i, month in time.long_months {
		assert time.parse_format(month, 'MMMM')!.month == i + 1
		assert time.parse_format(month[..3], 'MMM')!.month == i + 1
		assert time.parse_format('2024 ${month}', 'YYYY MMMM')!.month == i + 1
		assert time.parse_format('2024 ${month[..3]}', 'YYYY MMM')!.month == i + 1
	}
}

fn test_parse_format_terminal_weekday_names() {
	for day in time.long_days {
		for format, name in {
			'dddd': day
			'ddd':  day[..3]
			'dd':   day[..2]
		} {
			assert time.parse_format(name, format)!.day == 1
			parsed := time.parse_format('2024-07-15 ${name}', 'YYYY-MM-DD ${format}')!
			assert parsed.year == 2024 && parsed.month == 7 && parsed.day == 15
		}
	}
}

fn test_parse_format_rejects_incomplete_terminal_names() {
	for name in ['Ju', 'Jux', 'Januar'] {
		time.parse_format(name, 'MMMM') or { continue }
		assert false, 'invalid month name ${name} must be rejected'
	}
	for format, name in {
		'dddd': 'Monda'
		'ddd':  'Mo'
		'dd':   'M'
	} {
		time.parse_format(name, format) or { continue }
		assert false, 'incomplete weekday name ${name} must be rejected'
	}
}

fn test_parse_format_meridiem_hours() {
	for hour in 1 .. 13 {
		for marker in ['AM', 'PM', 'am', 'pm'] {
			token := if marker in ['AM', 'PM'] { 'A' } else { 'a' }
			expected := hour % 12 + if marker in ['PM', 'pm'] { 12 } else { 0 }
			for hour_token in ['h', 'hh'] {
				input_hour := if hour_token == 'hh' { '${hour:02}' } else { hour.str() }
				parsed := time.parse_format('${input_hour}:30:45${marker}', '${hour_token}:mm:ss${token}')!
				assert parsed.hour == expected && parsed.minute == 30 && parsed.second == 45
			}
		}
	}
}

fn test_parse_format_meridiem_before_hour() {
	assert time.parse_format('PM 02:30', 'A hh:mm')!.hour == 14
	assert time.parse_format('am 12:00', 'a hh:mm')!.hour == 0
}

fn test_parse_format_rejects_invalid_meridiem() {
	for input in ['12:00:00A', '12:00:00XM', '00:00:00AM', '13:00:00PM', '12:00:00am'] {
		time.parse_format(input, 'hh:mm:ssA') or { continue }
		assert false, 'invalid meridiem time ${input} must be rejected'
	}
	time.parse_format('12:00:00AM', 'hh:mm:ssa') or { return }
	assert false, 'lowercase meridiem requires lowercase input'
}

fn test_parse_format_preserves_unmarked_hours() {
	assert time.parse_format('00:00', 'hh:mm')!.hour == 0
	assert time.parse_format('23:30', 'hh:mm')!.hour == 23
}

fn test_parse_unpadded_clock_round_trip() {
	for clock in [[0, 0, 0], [3, 4, 5], [9, 9, 9], [10, 10, 10], [23, 40, 50], [23, 59, 59]] {
		value := time.new(
			year:   2024
			month:  7
			day:    15
			hour:   clock[0]
			minute: clock[1]
			second: clock[2]
		)
		for layout in ['YYYY-MM-DD k:m:s', 'YYYY-MM-DD H:m:s', 'YYYY-MM-DD h:m:sA', 'YYYY-MM-DD k:mm:ss',
			'YYYY-MM-DD HH:m:ss', 'YYYY-MM-DD HH:mm:s'] {
			// custom_format uses 24 at midnight for k, while parse_format documents 0..23.
			if clock[0] == 0 && layout.contains('k') {
				continue
			}
			encoded := value.custom_format(layout)
			decoded := time.parse_format(encoded, layout)!
			assert decoded == value, '${layout}: ${encoded}'
		}
	}
}

fn test_unpadded_clock_accepts_leading_zero() {
	value := time.parse_format('2024-07-15 03:04:05', 'YYYY-MM-DD k:m:s')!
	assert value.hour == 3 && value.minute == 4 && value.second == 5
	zero := time.parse_format('2024-07-15 0:0:0', 'YYYY-MM-DD k:m:s')!
	assert zero.hour == 0 && zero.minute == 0 && zero.second == 0
}

fn test_unpadded_clock_rejects_invalid_values() {
	for input in ['24:0:0', '0:60:0', '0:0:60', '123:0:0', '0:123:0', '0:0:123', ':0:0', '0::0',
		'0:0:', 'x:0:0', '0:x:0', '0:0:x'] {
		if value := time.parse_format(input, 'k:m:s') {
			assert false, '${input}: ${value}'
		}
	}
	for layout in ['kk:m:s', 'k:mm:s', 'k:m:ss'] {
		if value := time.parse_format('3:4:5', layout) {
			assert false, '${layout}: ${value}'
		}
	}
}

fn test_custom_format_pads_four_digit_years() {
	for year, expected in {
		0:     '0000'
		1:     '0001'
		9:     '0009'
		99:    '0099'
		100:   '0100'
		999:   '0999'
		1000:  '1000'
		2024:  '2024'
		9999:  '9999'
		10000: '10000'
	} {
		t := time.Time{ year: year, month: 1, day: 1 }
		assert t.custom_format('YYYY') == expected
		assert t.custom_format('YYYY-MM-DD') == '${expected}-01-01'
	}
}

fn test_custom_format_pads_last_two_year_digits() {
	for year, expected in {
		0:     '00'
		1:     '01'
		99:    '99'
		100:   '00'
		999:   '99'
		2024:  '24'
		12345: '45'
	} {
		assert time.Time{ year: year }.custom_format('YY') == expected
	}
}

fn test_custom_format_small_year_roundtrip() {
	for year in [0, 1, 100, 999] {
		t := time.new(year: year, month: 1, day: 1)
		assert time.parse_format(t.custom_format('YYYY-MM-DD'), 'YYYY-MM-DD')!.year == year
	}
}

fn test_custom_format_preserves_negative_years() {
	for year, expected in {
		-1:     '-1|'
		-99:    '-99|9'
		-100:   '-100|00'
		-999:   '-999|99'
		-2024:  '-2024|02'
		-99999: '-99999|99'
	} {
		t := time.Time{ year: year }
		assert t.custom_format('YYYY|YY') == expected
		assert t.custom_format('N YYYY|YY') == 'AD ${expected}'
		assert t.custom_format('NN YYYY|YY') == 'Anno Domini ${expected}'
	}
}

fn test_custom_format() {
	date := time.now()
	assert date.custom_format('YYYY-MM-DD HH:mm') == date.format()
	assert date.custom_format('MMM') == date.smonth()

	test_str := 'M MM Mo MMM MMMM\nD DD DDD DDDD\nd dd ddd dddd\nYY YYYY a A\nH HH h hh k kk i ii e\nm mm s ss Z ZZ ZZZ\nDo DDDo Q Qo QQ\nN NN w wo ww\nM/D/YYYY N-HH:mm:ss Qo?a'

	println(date.custom_format(test_str))
}

fn test_hours() {
	assert time.parse('2023-08-04 00:00:45')!.custom_format('ii A i a hh A h a') == '00 AM 0 am 12 AM 12 am'
	assert time.parse('2023-08-04 01:00:45')!.custom_format('ii A i a hh A h a') == '01 AM 1 am 01 AM 1 am'
	assert time.parse('2023-08-04 02:00:45')!.custom_format('ii A i a hh A h a') == '02 AM 2 am 02 AM 2 am'
	assert time.parse('2023-08-04 03:00:45')!.custom_format('ii A i a hh A h a') == '03 AM 3 am 03 AM 3 am'
	assert time.parse('2023-08-04 04:00:45')!.custom_format('ii A i a hh A h a') == '04 AM 4 am 04 AM 4 am'
	assert time.parse('2023-08-04 05:00:45')!.custom_format('ii A i a hh A h a') == '05 AM 5 am 05 AM 5 am'
	assert time.parse('2023-08-04 06:00:45')!.custom_format('ii A i a hh A h a') == '06 AM 6 am 06 AM 6 am'
	assert time.parse('2023-08-04 07:00:45')!.custom_format('ii A i a hh A h a') == '07 AM 7 am 07 AM 7 am'
	assert time.parse('2023-08-04 08:00:45')!.custom_format('ii A i a hh A h a') == '08 AM 8 am 08 AM 8 am'
	assert time.parse('2023-08-04 09:00:45')!.custom_format('ii A i a hh A h a') == '09 AM 9 am 09 AM 9 am'
	assert time.parse('2023-08-04 10:00:45')!.custom_format('ii A i a hh A h a') == '10 AM 10 am 10 AM 10 am'
	assert time.parse('2023-08-04 11:00:45')!.custom_format('ii A i a hh A h a') == '11 AM 11 am 11 AM 11 am'
	assert time.parse('2023-08-04 12:00:45')!.custom_format('ii A i a hh A h a') == '12 PM 12 pm 12 PM 12 pm'
	assert time.parse('2023-08-04 13:00:45')!.custom_format('ii A i a hh A h a') == '01 PM 1 pm 01 PM 1 pm'
	assert time.parse('2023-08-04 14:00:45')!.custom_format('ii A i a hh A h a') == '02 PM 2 pm 02 PM 2 pm'
	assert time.parse('2023-08-04 15:00:45')!.custom_format('ii A i a hh A h a') == '03 PM 3 pm 03 PM 3 pm'
	assert time.parse('2023-08-04 16:00:45')!.custom_format('ii A i a hh A h a') == '04 PM 4 pm 04 PM 4 pm'
	assert time.parse('2023-08-04 17:00:45')!.custom_format('ii A i a hh A h a') == '05 PM 5 pm 05 PM 5 pm'
	assert time.parse('2023-08-04 18:00:45')!.custom_format('ii A i a hh A h a') == '06 PM 6 pm 06 PM 6 pm'
	assert time.parse('2023-08-04 19:00:45')!.custom_format('ii A i a hh A h a') == '07 PM 7 pm 07 PM 7 pm'
	assert time.parse('2023-08-04 20:00:45')!.custom_format('ii A i a hh A h a') == '08 PM 8 pm 08 PM 8 pm'
	assert time.parse('2023-08-04 21:00:45')!.custom_format('ii A i a hh A h a') == '09 PM 9 pm 09 PM 9 pm'
	assert time.parse('2023-08-04 22:00:45')!.custom_format('ii A i a hh A h a') == '10 PM 10 pm 10 PM 10 pm'
	assert time.parse('2023-08-04 23:00:45')!.custom_format('ii A i a hh A h a') == '11 PM 11 pm 11 PM 11 pm'
}

fn test_hours_k_and_kk() {
	test_time := time.Time{
		year:       2024
		month:      7
		day:        15
		hour:       14
		minute:     30
		second:     45
		nanosecond: 123456789
	}
	assert test_time.custom_format('MM.DD.YYYY k:mm:ss') == '07.15.2024 14:30:45'
	assert test_time.custom_format('MM.DD.YYYY kk:mm:ss') == '07.15.2024 14:30:45'
}

fn test_zero_date() {
	zero_date := time.Time{}
	res :=
		zero_date.custom_format('M MM Mo MMM MMMM |1| D DD DDD DDDD |2| d dd ddd dddd |3| YY YYYY a A |4| H HH h hh k kk i ii e |5| m mm s ss |6| Do DDDo Q Qo QQ |7| N NN |8| M/D/YYYY N-HH:mm:ss Qo?a')
	assert res == '0 00 0th Jan January |1| 0 00 0 000 |2| 5 Fr Fri Friday |3| 00 0000 am AM |4| 0 00 12 12 24 24 0 00 e |5| 0 00 0 00 |6| 0th 0th 1 1st 01 |7| AD Anno Domini |8| 0/0/0000 AD-00:00:00 1st?am'
}

fn test_quarter() {
	pattern := '2025-xx-27t12:34:56z'
	expect := [1, 1, 1, 2, 2, 2, 3, 3, 3, 4, 4, 4]
	mut want := []int{len: 12}
	for n in 0 .. 12 {
		tt := time.parse_rfc3339(pattern.replace('xx', '${n + 1:02}'))!
		want[n] = tt.custom_format('Q').int()
	}
	assert want == expect

	turing := time.parse_format('1912-06-23', 'YYYY-MM-DD')! // Alan Turing was born
	assert turing.custom_format('Qo') == '2nd'
	mccarthy := time.parse_format('1927-09-04', 'YYYY-MM-DD')! // John McCarthy was born
	assert mccarthy.custom_format('QQ') == '03'
}

// A fixed instant well outside the current year, so the branches of
// `clean()`/`clean12()` that consult `now()` take the same path on every run.
fn fixed_instant() time.Time {
	return time.new(time.Time{
		year:       2001
		month:      2
		day:        3
		hour:       4
		minute:     5
		second:     6
		nanosecond: 0
	})
}

fn test_clean_falls_back_to_format_for_a_year_that_is_not_the_current_one() {
	t := fixed_instant()
	assert t.clean() == t.format()
	assert t.clean12() == t.format()
	assert t.clean() == '2001-02-03 04:05'
}

fn test_clean_uses_a_short_form_inside_the_current_year() {
	year := time.now().year
	// Two dates in the current year: at most one of them can be today, and the
	// branch taken for a date that *is* today is asserted separately below.
	dates := [
		time.new(time.Time{
			year:   year
			month:  2
			day:    14
			hour:   9
			minute: 7
			second: 0
		}),
		time.new(time.Time{
			year:   year
			month:  8
			day:    23
			hour:   16
			minute: 45
			second: 0
		}),
	]
	for t in dates {
		if t.day == time.now().day {
			continue
		}
		assert t.clean() == '${t.smonth()} ${t.day} ${t.hour:02d}:${t.minute:02d}'
		assert t.clean12().len > 0
	}
}

fn test_clean_uses_a_time_only_form_for_today() {
	now := time.now()
	t := time.new(time.Time{
		year:   now.year
		month:  now.month
		day:    now.day
		hour:   1
		minute: 2
		second: 0
	})
	assert t.clean() == '01:02'
	assert t.clean12() == '1:02 a.m.'
}

fn test_to_json_quotes_the_rfc3339_form() {
	t := fixed_instant()
	assert t.to_json() == '"' + t.format_rfc3339() + '"'
	assert t.to_json() == '"2001-02-03T04:05:06.000Z"'
}

fn test_from_json_number_accepts_a_unix_timestamp_string() {
	t := fixed_instant()
	mut decoded := time.Time{}
	decoded.from_json_number('${t.unix()}')!
	assert decoded.unix() == t.unix()
	assert decoded.unix_nano() == t.unix_nano()
}

fn test_from_json_string_accepts_rfc3339_and_a_unix_timestamp() {
	t := fixed_instant()

	mut decoded := time.Time{}
	decoded.from_json_string(t.format_rfc3339())!
	assert decoded.unix() == t.unix()
	assert decoded.unix_nano() == t.unix_nano()

	mut from_unix := time.Time{}
	from_unix.from_json_string('${t.unix()}')!
	assert from_unix.unix() == t.unix()

	mut bad := time.Time{}
	bad.from_json_string('not a time') or {
		assert err.msg() == 'Expected iso8601/rfc3339/unix time but got: not a time'
		return
	}
	assert false, 'from_json_string() should have rejected a non-time string'
}

fn test_from_json_string_round_trips_the_quoted_form() {
	t := fixed_instant()
	mut decoded := time.Time{}
	decoded.from_json_string(t.to_json())!
	assert decoded.unix() == t.unix()
	assert decoded.unix_nano() == t.unix_nano()
}

fn test_stopwatch_restart_zeros_the_elapsed_time() {
	mut sw := time.new_stopwatch()
	sw.end = sw.start + u64(10 * time.millisecond)
	sw.pause()
	assert sw.elapsed() == 10 * time.millisecond
	sw.restart()
	assert sw.end == 0
	sw.stop()
	// The previous paused interval must be cleared, regardless of scheduling
	// delays between restarting and stopping the watch.
	assert sw.elapsed() == time.Duration(i64(sw.end - sw.start))
}

fn test_ticks_advances() {
	first := time.ticks()
	// A millisecond count can have a coarser resolution, as GetTickCount64
	// does on Windows. Bound the wait with an independent monotonic clock
	// so a broken ticks() implementation still fails instead of hanging.
	deadline := time.sys_mono_now() + time.second
	mut second := first
	for second <= first && time.sys_mono_now() < deadline {
		time.sleep(time.millisecond)
		second = time.ticks()
	}
	assert second > first
}

fn test_long_weekday_str_names_the_day() {
	assert fixed_instant().long_weekday_str() == 'Saturday'
	assert time.new(time.Time{
		year:  2024
		month: 2
		day:   29
	}).long_weekday_str() == 'Thursday'
}

fn test_duration_sys_milliseconds_truncates_to_whole_milliseconds() {
	assert time.Duration(2 * time.second).sys_milliseconds() == 2000
	assert time.Duration(3 * time.millisecond).sys_milliseconds() == 3
	// Below a whole millisecond truncates towards zero.
	assert time.Duration(999 * time.microsecond).sys_milliseconds() == 0
	// Durations meant as "wait for ever" are signalled with -1. The boundary
	// itself is still a normal timeout, so only strictly larger values map to -1.
	assert time.Duration(2147483647 * time.millisecond).sys_milliseconds() == 2147483647
	assert time.Duration(2147483648 * time.millisecond).sys_milliseconds() == -1
	// A negative timeout is reported as 0, matching Unix poll() semantics.
	assert time.Duration(-1 * time.second).sys_milliseconds() == 0
}
