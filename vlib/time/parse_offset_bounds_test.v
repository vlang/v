import time

fn test_parse_iso8601_rejects_out_of_range_offsets() {
	for offset in ['+24:00', '-24:00', '+00:60', '-00:60', '+23:60', '-23:60', '+99:99', '-99:99',
		'+-1:00', '+01:-1'] {
		for clock in ['00:00:00', '00:00:00.123456'] {
			input := '2020-01-02T${clock}${offset}'
			if value := time.parse_iso8601(input) {
				assert false, 'accepted ${input} as ${value}'
			}
		}
	}
}

fn test_parse_rfc3339_rejects_out_of_range_offsets() {
	for offset in ['+24:00', '-24:00', '+00:60', '-00:60', '+23:60', '-23:60', '+99:99', '-99:99'] {
		for clock in ['00:00:00', '00:00:00.123456'] {
			input := '2020-01-02T${clock}${offset}'
			if value := time.parse_rfc3339(input) {
				assert false, 'accepted ${input} as ${value}'
			}
		}
	}
}

fn test_parse_timezone_boundaries_preserve_instant() ! {
	wall := time.parse_rfc3339('2020-01-02T00:00:00Z')!
	for minutes in [0, 1, 59, 60, 23 * 60, 23 * 60 + 59] {
		for sign in ['+', '-'] {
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

fn test_parse_iso8601_scales_a_fraction_before_an_offset() {
	for fraction, nanosecond in {
		'5':         500_000_000
		'05':        50_000_000
		'123':       123_000_000
		'123456':    123_456_000
		'123456789': 123_456_789
	} {
		for offset in ['+01:00', '-01:00', '+00:00', 'Z'] {
			s := '2024-01-15T10:00:00.${fraction}${offset}'
			t := time.parse_iso8601(s)!
			assert t.nanosecond == nanosecond, s
			assert t.unix() == time.parse_rfc3339(s)!.unix(), s
			assert t.nanosecond == time.parse_rfc3339(s)!.nanosecond, s
		}
	}
}
