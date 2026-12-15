import time

// A date that does not have the `YYYY-MM-DD` shape is an error, not 0000-01-01.
fn test_parse_rfc3339_rejects_a_malformed_date() {
	for s in ['1795606-12T18:43:12Z', '0449-10316T08:58:03Z', '1668 12-30T08:29:19Z',
		'2024/01/15T10:00:00Z', '20240115T10:00:00+01:00', 'abcd-ef-ghT10:00:00Z'] {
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

// The zone suffix must be exactly `Z`, `z`, `+hh:mm` or `-hh:mm`, after an
// optional fraction of at least one digit.
fn test_parse_rfc3339_rejects_a_malformed_offset() {
	for s in ['2024-01-15T10:00:00ZZ', '2024-01-15T10:00:00.Z', '2024-01-15T10:00:00+24:Z',
		'2024-01-15T10:00:00+05:6 ', '2024-01-15T10:00:00+05:30Z', '2024-01-15T10:00:00Z00:00',
		'2024-01-15T10:00:00+0:30', '2024-01-15T10:00:00+5a:30', '2024-01-15T10:00:00.5+0530',
		'2024-01-15T10:00:00.', '2024-01-15T10:00:00-58:00', '2024-01-15T10:00:00+05:60'] {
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
