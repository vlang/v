fn test_int_literal_with_leading_zeros_is_decimal() {
	assert 010 == 10
	x := 0010
	assert x == 10
	assert f64(010) == 10.0
	y := 08
	assert y == 8
	assert 000 == 0
}

fn test_prefixed_int_literals_keep_their_base() {
	assert 0x10 == 16
	assert 0b101 == 5
	assert 0o17 == 15
	assert 0_10 == 10
}
