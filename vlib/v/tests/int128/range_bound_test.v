fn test_computed_u128_range_bound() {
	start := (u128(1) << 64) - 1
	mut count := 0
	for _ in start .. start + 3 {
		count++
	}
	assert count == 3
}

fn test_computed_i128_range_bound() {
	start := (i128(1) << 64) - 1
	mut count := 0
	step := 3
	for i in start .. start + step {
		assert i == start + count
		count++
	}
	assert count == 3
}
