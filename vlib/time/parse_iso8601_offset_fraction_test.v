import time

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
