import time

// RFC 9110, section 5.6.7: a two-digit year in the rfc850-date format is moved
// to the previous century only when it appears to be more than 50 years in the
// future.

// rfc850 returns an rfc850-date for 1 January of `year`, with a two-digit year.
fn rfc850(year int) string {
	return 'Monday, 01-Jan-${year % 100:02} 00:00:00 GMT'
}

fn test_two_digit_year_in_the_near_future_stays_in_this_century() {
	now_year := time.now().year
	for ahead in [1, 10, 30, 50] {
		year := now_year + ahead
		r := time.parse_rfc2616(rfc850(year))!
		assert r.year == year, rfc850(year)
	}
}

fn test_two_digit_year_far_in_the_future_is_in_the_previous_century() {
	now_year := time.now().year
	for ahead in [51, 75, 99] {
		year := now_year + ahead
		r := time.parse_rfc2616(rfc850(year))!
		assert r.year == year - 100, rfc850(year)
	}
}

fn test_two_digit_year_in_the_past_stays_in_the_past() {
	now_year := time.now().year
	for ago in [0, 1, 25, 49] {
		year := now_year - ago
		r := time.parse_rfc2616(rfc850(year))!
		assert r.year == year, rfc850(year)
	}
}
