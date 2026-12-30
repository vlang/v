import time

fn test_parse_format_kk_accepts_a_padded_24_hour_clock() {
	t := time.parse_format('23:59:58', 'kk:mm:ss')!
	assert t.hour == 23
	assert t.minute == 59
	assert t.second == 58
	assert time.parse_format('00:00:00', 'kk:mm:ss')!.hour == 0
	// custom_format emits 24 for midnight with k/kk.
	assert time.parse_format('24:00:00', 'kk:mm:ss')!.hour == 0
}

fn test_parse_format_kk_rejects_an_out_of_range_hour() {
	if _ := time.parse_format('25:00:00', 'kk:mm:ss') {
		assert false, '25 is not a valid hour'
	} else {
		assert err.msg().contains('hour must be')
	}
}

fn test_time_parse_error_code_matches_its_message() {
	if _ := time.parse('2024-13-01 00:00:00') {
		assert false, 'an out-of-range month must be rejected'
	} else {
		assert err.code() == 4
		assert err.msg().contains('code: 4')
	}
}

fn test_parse_format_dd_short_input_reports_day() {
	if _ := time.parse_format('1', 'DD') {
		assert false, 'DD requires two digits'
	} else {
		assert err.msg().contains('day was specified')
	}
}

fn test_parse_rfc2822_rejects_a_non_numeric_zone_offset() {
	if _ := time.parse_rfc2822('Fri, 11 Jul 1980 21:23:42 +0a00') {
		assert false, 'a non-numeric zone offset must be rejected'
	} else {
		assert err.msg().contains('invalid time zone: +0a00')
	}
}

fn test_parse_format_numeric_weekday_ranges() {
	for token in ['d', 'c'] {
		for digit in 0 .. 10 {
			valid := if token == 'd' { digit <= 6 } else { digit >= 1 && digit <= 7 }
			if _ := time.parse_format('2024-01-15 ${digit}', 'YYYY-MM-DD ${token}') {
				assert valid, '${token} accepted ${digit}'
			} else {
				assert !valid, '${token} rejected ${digit}'
				assert err.msg().contains('weekday')
			}
		}
	}
}
