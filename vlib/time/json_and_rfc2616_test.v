module time

fn test_json_string_round_trips_and_accepts_unquoted_values() {
	reference := parse_iso8601('2026-02-14T09:07:06.123Z')!
	for input in [reference.to_json(), reference.format_rfc3339()]! {
		mut decoded := Time{}
		decoded.from_json_string(input)!
		assert decoded.unix() == reference.unix()
		assert decoded.format_rfc3339() == reference.format_rfc3339()
	}
	mut timestamp := Time{}
	timestamp.from_json_string('42')!
	assert timestamp.unix() == 42
	timestamp.from_json_string('"42"')!
	assert timestamp.unix() == 42
}

fn test_json_string_rejects_empty_and_short_invalid_values() {
	for input in ['', 'null', '"', '""', 'bad', '-', '--', '1-2', '+42'] {
		mut decoded := Time{}
		if _ := decoded.from_json_string(input) {
			assert false, 'accepted invalid time: ${input}'
		}
	}
}

fn test_json_string_accepts_signed_unix_timestamp_boundaries() {
	for value in [i64(0), -42, max_i64, min_i64]! {
		for input in [value.str(), '"${value}"']! {
			mut decoded := Time{}
			decoded.from_json_string(input)!
			assert decoded.unix() == value
		}
	}
}

fn test_json_string_rejects_unix_timestamp_overflow() {
	for value in ['9223372036854775808', '-9223372036854775809'] {
		for input in [value, '"${value}"'] {
			mut decoded := Time{}
			if _ := decoded.from_json_string(input) {
				assert false, 'accepted overflowing timestamp: ${input}'
			}
		}
	}
}

// RFC 9110, section 5.6.7: a two-digit year in the rfc850-date format is moved
// to the previous century only when it appears to be more than 50 years in the
// future.

// rfc850 returns an rfc850-date for 1 January of `year`, with a two-digit year.
fn rfc850(year int) string {
	return 'Monday, 01-Jan-${year % 100:02} 00:00:00 GMT'
}

fn test_two_digit_year_in_the_near_future_stays_in_the_future() {
	now_year := utc().year
	for ahead in [1, 10, 30, 50] {
		year := now_year + ahead
		r := parse_rfc2616(rfc850(year))!
		assert r.year == year, rfc850(year)
	}
}

fn test_two_digit_year_far_in_the_future_is_in_the_previous_century() {
	now_year := utc().year
	for ahead in [51, 75, 99] {
		year := now_year + ahead
		r := parse_rfc2616(rfc850(year))!
		assert r.year == year - 100, rfc850(year)
	}
}

fn test_two_digit_year_in_the_past_stays_in_the_past() {
	now_year := utc().year
	for ago in [0, 1, 25, 49] {
		year := now_year - ago
		r := parse_rfc2616(rfc850(year))!
		assert r.year == year, rfc850(year)
	}
}

fn test_rfc850_compares_the_complete_timestamp_at_the_cutoff() {
	current := new(year: 2026, month: 8, day: 12, hour: 11, minute: 34, second: 21)
	for sec in [20, 21, 22] {
		candidate := new(year: 2076, month: 8, day: 12, hour: 11, minute: 34, second: sec)
		result := rfc850_date(candidate, current)!
		expected_year := if sec == 22 { 1976 } else { 2076 }
		assert result.year == expected_year
		assert result.unix() == new(
			year:   expected_year
			month:  8
			day:    12
			hour:   11
			minute: 34
			second: sec
		).unix()
	}
}

fn test_rfc850_rolls_into_next_century_and_checks_leap_days() {
	current := new(year: 2099, month: 12, day: 31)
	assert rfc850_date(new(year: 2000, month: 1, day: 1), current)!.year == 2100
	assert rfc850_date(new(year: 2098, month: 7, day: 1), current)!.year == 2098
	leap := new(year: 2000, month: 2, day: 29)
	assert rfc850_date(leap, new(year: 1999))! == leap
	if invalid := rfc850_date(leap, current) {
		assert false, '2100 is not a leap year: ${invalid}'
	}
}
