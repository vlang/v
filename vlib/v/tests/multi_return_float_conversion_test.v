fn narrow_pair(x f64) (int, f32) {
	return 1, x
}

fn wide_pair(x f32) (int, f64) {
	return 2, x
}

fn optional_pair(x f64) ?(int, f32) {
	return 3, x
}

fn result_pair(x f32) !(f64, int) {
	return x, 4
}

fn test_multi_return_float_conversion() {
	a, b := narrow_pair(2.5)
	assert a == 1
	assert b == f32(2.5)
	c, d := wide_pair(f32(-3.75))
	assert c == 2
	assert d == -3.75
	e, f := optional_pair(1.25) or { panic('unexpected none') }
	assert e == 3
	assert f == f32(1.25)
	g, h := result_pair(f32(4.5)) or { panic(err) }
	assert g == 4.5
	assert h == 4
}
