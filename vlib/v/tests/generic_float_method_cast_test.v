fn parse_float[T](text string) T {
	return T(text.f64())
}

fn parse_local[T](text string) T {
	value := T(text.f64())
	return value
}

fn test_generic_float_method_cast() {
	assert parse_float[f64]('2.5') == 2.5
	assert parse_float[f32]('2.5') == f32(2.5)
	assert parse_local[f32]('16777217') == f32(16777216)
}
