import toml

// A local time has no time zone; an offset is only valid in an offset date-time.
fn test_local_time_with_an_offset_is_rejected() {
	for value in ['17:45:00+02:00', '17:45:00-05:00', '17:45:00Z', '17:45:00z', '17:45:00.5Z',
		'[17:45:00Z]', '{ t = 17:45:00+01:00 }'] {
		if _ := toml.parse_text('x = ${value}') {
			assert false, '`${value}` should be rejected'
		}
	}
}

fn test_local_times_and_offset_date_times_still_parse() {
	for value in ['17:45:00', '17:45:00.123', '1979-05-27T07:32:00Z', '1979-05-27T07:32:00+02:00',
		'1979-05-27T07:32:00-05:00', '1979-05-27 07:32:00Z', '1979-05-27T07:32:00'] {
		toml.parse_text('x = ${value}') or {
			assert false, '`${value}` should parse: ${err.msg()}'
		}
	}
}
