fn test_int_literal_with_leading_zeros_is_decimal() {
	assert 010 == 10
	x := 0010
	assert x == 10
	assert f64(010) == 10.0
	y := 08
	assert y == 8
	assert 000 == 0
}
