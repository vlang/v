import time

// Regression test for #38126: an if-expression guard whose then branch is a
// `time.Time - time.Time` infix must type the lowered temporary as
// `time.Duration`, not as the guard payload type `time.Time`.
fn guard_duration(deadline ?time.Time) time.Duration {
	timeout := if limit := deadline {
		limit - time.now()
	} else {
		time.second
	}
	return timeout
}

fn test_if_guard_time_minus_time_yields_duration() {
	assert guard_duration(none) == time.second
	deadline := time.now().add(2 * time.second)
	remaining := guard_duration(deadline)
	assert remaining > time.second
	assert remaining <= 2 * time.second
}
