module math

fn test_geom() {
	assert geometric_mean([2.0, 8.0]) == 4.0
}

fn test_geom_avoids_product_overflow_underflow() {
	got_big := geometric_mean([1e308, 1e308])
	assert got_big != math.inf(1) && got_big != 0
	assert math.abs(got_big / 1e308 - 1.0) < 1e-12
	got_small := geometric_mean([1e-300, 1e-300])
	assert got_small != 0 && got_small != math.inf(1)
	assert math.abs(got_small / 1e-300 - 1.0) < 1e-12
}
