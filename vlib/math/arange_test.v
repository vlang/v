module math

fn test_arange() {
	v := arange(0, 5, 1)
	assert v == [0.0, 1.0, 2.0, 3.0, 4.0]
}

fn test_arange_step_stops_advancing() {
	// 1e20 + 1.0 rounds back to 1e20 in f64: without a non-advance guard
	// this finite range never terminates.
	v := arange(1e20, 1e20 + 32768.0, 1.0)
	assert v.len == 1
	assert v[0] == 1e20
	w := arange(-1e20, -1e20 - 32768.0, -1.0)
	assert w.len == 1
	assert w[0] == -1e20
}
