module time

fn test_calendar_duration_str_subsecond_carry() {
	assert CalendarDuration{}.str() == 'PT0S'
	assert CalendarDuration{
		milliseconds: 500
	}.str() == 'PT0.5S'
	assert CalendarDuration{
		milliseconds: 1000
	}.str() == 'PT1S'
	assert CalendarDuration{
		milliseconds: 1500
	}.str() == 'PT1.5S'
	assert CalendarDuration{
		microseconds: 1_500_000
	}.str() == 'PT1.5S'
	assert CalendarDuration{
		nanoseconds: 2_500_000_000
	}.str() == 'PT2.5S'
	assert CalendarDuration{
		seconds:      1
		milliseconds: 1500
	}.str() == 'PT2.5S'
	assert CalendarDuration{
		milliseconds: 999
		microseconds: 999
		nanoseconds:  1000
	}.str() == 'PT1S'
	assert CalendarDuration{
		milliseconds: 999
		microseconds: 999
		nanoseconds:  1001
	}.str() == 'PT1.000000001S'
	assert CalendarDuration{
		seconds:     0
		nanoseconds: 1
	}.str() == 'PT0.000000001S'
	assert CalendarDuration{
		hours:        1
		minutes:      2
		seconds:      3
		milliseconds: 1500
	}.str() == 'PT1H2M4.5S'
	assert CalendarDuration{
		years:        1
		milliseconds: 1500
	}.str() == 'P1YT1.5S'
}

fn test_calendar_duration_str_negative() {
	assert CalendarDuration{
		milliseconds: -1500
	}.str() == '-PT1.5S'
	assert CalendarDuration{
		seconds:      -1
		milliseconds: -1500
	}.str() == '-PT2.5S'
	assert CalendarDuration{
		microseconds: -1_500_000
	}.str() == '-PT1.5S'
	assert CalendarDuration{
		nanoseconds: -2_500_000_000
	}.str() == '-PT2.5S'
	assert CalendarDuration{
		milliseconds: -999
		microseconds: -999
		nanoseconds:  -1000
	}.str() == '-PT1S'
	assert CalendarDuration{
		years:        -1
		milliseconds: -1500
	}.str() == '-P1YT1.5S'
}

fn test_calendar_duration_str_extreme_values() {
	assert CalendarDuration{
		milliseconds: 10_000_000_000_000
	}.str() == 'PT10000000000S'
	assert CalendarDuration{
		milliseconds: max_i64
	}.str() == 'PT9223372036854775.807S'
	assert CalendarDuration{
		milliseconds: min_i64
	}.str() == '-PT9223372036854775.808S'
	assert CalendarDuration{
		seconds:      max_i64
		milliseconds: 1500
	}.str() == 'PT9223372036854775808.5S'
	assert CalendarDuration{
		seconds:      min_i64
		milliseconds: -1500
	}.str() == '-PT9223372036854775809.5S'
	assert CalendarDuration{
		seconds:      max_i64
		milliseconds: max_i64
		microseconds: max_i64
		nanoseconds:  max_i64
	}.str() == 'PT9232604641487039474.437582807S'
	assert CalendarDuration{
		seconds:      min_i64
		milliseconds: min_i64
		microseconds: min_i64
		nanoseconds:  min_i64
	}.str() == '-PT9232604641487039475.438583808S'
}

fn test_calendar_duration_str_roundtrip() ! {
	cases := [
		CalendarDuration{
			milliseconds: 1000
		},
		CalendarDuration{
			milliseconds: 1500
		},
		CalendarDuration{
			microseconds: 1_500_000
		},
		CalendarDuration{
			nanoseconds: 2_500_000_000
		},
		CalendarDuration{
			seconds:      1
			milliseconds: 1500
		},
		CalendarDuration{
			milliseconds: 999
			microseconds: 999
			nanoseconds:  1001
		},
		CalendarDuration{
			milliseconds: -1500
		},
		CalendarDuration{
			seconds:      -1
			milliseconds: -1500
		},
		CalendarDuration{
			years:        1
			months:       2
			days:         3
			hours:        4
			minutes:      5
			seconds:      6
			milliseconds: 1789
		},
	]
	for d in cases {
		encoded := d.str()
		parsed := parse_calendar_duration(encoded)!
		assert parsed.str() == encoded
		assert parsed.time_part() == d.time_part()
	}
}
