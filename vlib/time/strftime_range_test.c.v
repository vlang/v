module time

fn test_strftime_calendar_after_year_3000() {
	t := parse('3001-06-28 17:23:45')!
	tm := strftime_calendar(t.unix())
	assert tm.tm_year == 1101
	assert tm.tm_mon == 5
	assert tm.tm_mday == 28
	assert tm.tm_hour == 17
	assert tm.tm_min == 23
	assert tm.tm_sec == 45
	assert tm.tm_wday == 0 // Sunday
	assert tm.tm_yday == 178
	assert tm.tm_isdst == 0
}

fn test_strftime_calendar_leap_year_and_pre_epoch() {
	leap := strftime_calendar(parse('3200-02-29 00:00:00')!.unix())
	assert leap.tm_year == 1300
	assert leap.tm_mon == 1
	assert leap.tm_mday == 29
	assert leap.tm_yday == 59
	assert leap.tm_wday == 2 // Tuesday
	before_epoch := strftime_calendar(-1)
	assert before_epoch.tm_year == 69
	assert before_epoch.tm_mon == 11
	assert before_epoch.tm_mday == 31
	assert before_epoch.tm_hour == 23
	assert before_epoch.tm_min == 59
	assert before_epoch.tm_sec == 59
	assert before_epoch.tm_wday == 3 // Wednesday
	assert before_epoch.tm_yday == 364
}

fn test_strftime_accepts_the_portable_calendar_conversion() {
	for input, expected in {
		'3001-06-28 17:23:45': '3001-06-28 17:23:45 179 0'
		'3200-02-29 00:00:00': '3200-02-29 00:00:00 060 2'
		'9999-12-31 23:59:59': '9999-12-31 23:59:59 365 5'
	} {
		tm := strftime_calendar(parse(input)!.unix())
		mut buffer := [64]char{}
		written := C.strftime(&buffer[0], uint(sizeof(buffer)), c'%Y-%m-%d %H:%M:%S %j %w', &tm)
		assert written == expected.len
		// strftime has written a terminated string within this fixed buffer.
		actual := unsafe { cstring_to_vstring(&buffer[0]) }
		assert actual == expected
	}
}

fn test_strftime_formats_dates_beyond_windows_gmtime_range() {
	for value in ['3000-12-30 00:00:00', '3001-01-02 12:34:56', '3001-06-28 17:23:45',
		'3200-02-29 00:00:00', '9999-12-31 23:59:59'] {
		t := parse(value)!
		assert t.strftime('%Y-%m-%d %H:%M:%S') == value
	}
	future := parse('3000-12-30 00:00:00')!.add_days(180)
	assert future.strftime('%Y-%m-%d %j %w') == '3001-06-28 179 0'
}

fn test_strftime_preserves_far_future_location_wall_time() {
	for offset in ['+02:30', '-03:30'] {
		t := parse_rfc3339('3001-06-28T00:15:45${offset}')!
		assert t.strftime('%Y-%m-%d %H:%M:%S %z') == '3001-06-28 00:15:45 ${offset.replace(':', '')}'
	}
}
