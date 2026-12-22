module transform

// test_growth_follows_the_prediction verifies that an array grows once to what the rest of the work
// is predicted to append, plus an eighth, and not at all when that fits or nothing is left to do.
fn test_growth_follows_the_prediction() {
	// A quarter of the cost appended 100 elements, so the rest appends 300.
	assert predicted_growth(100, 125, 0, 1, 4) == 100 + 337 - 125
	// Elements that were there before the work do not count as appended by it.
	assert predicted_growth(1100, 1200, 1000, 1, 4) == 1200
	assert predicted_growth(100, 437, 0, 1, 4) == 0
	assert predicted_growth(100, 100, 0, 4, 4) == 0
	assert predicted_growth(100, 100, 0, 0, 4) == 0
}

// test_a_growth_is_at_least_a_doubling verifies that a prediction just above the capacity
// does not lead to a copy that the next batch makes too small again.
fn test_a_growth_is_at_least_a_doubling() {
	assert predicted_growth(1000, 1100, 0, 8, 9) == 1100
}

// test_a_prediction_beyond_the_largest_array_is_dropped verifies that such a prediction leaves the
// growth to the append, and that a large capacity is not doubled beyond that size.
fn test_a_prediction_beyond_the_largest_array_is_dropped() {
	assert predicted_growth(1_000_000_000, 1_100_000_000, 0, 1, 1000) == 0
	assert predicted_growth(1_500_000_000, 1_600_000_000, 0, 9, 10) == 87_499_999
}
