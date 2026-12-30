import time

fn delay(deadline ?time.Time) time.Duration {
	timeout := if limit := deadline { limit - time.unix(10) } else { time.second }
	return timeout
}

fn test_if_guard_uses_operator_result_type() {
	assert delay(time.unix(15)) == 5 * time.second
	assert delay(none) == time.second
}
