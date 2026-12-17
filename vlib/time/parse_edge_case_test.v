import time

fn test_parse_format_kk_accepts_a_padded_24_hour_clock() {
	t := time.parse_format('23:59:58', 'kk:mm:ss')!
	assert t.hour == 23
	assert t.minute == 59
	assert t.second == 58
	assert time.parse_format('00:00:00', 'kk:mm:ss')!.hour == 0
}

fn test_parse_format_kk_rejects_an_out_of_range_hour() {
	if _ := time.parse_format('24:00:00', 'kk:mm:ss') {
		assert false, '24 is not a valid hour'
	} else {
		assert err.msg().contains('hour must be')
	}
}

fn test_parse_rfc2822_rejects_a_non_numeric_zone_offset() {
	if _ := time.parse_rfc2822('Fri, 11 Jul 1980 21:23:42 +0a00') {
		assert false, 'a non-numeric zone offset must be rejected'
	} else {
		assert err.msg().contains('invalid time zone: +0a00')
	}
}
