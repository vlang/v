// https://github.com/vlang/v/issues/37826
// `T(text.f64())` must be accepted when `T` is `f32`: the cast performs
// the numeric conversion, so the operand call is not validated against
// the cast target as its expected type.
fn parse[T](text string) T {
	return T(text.f64())
}

fn test_generic_float_cast_of_method_call() {
	assert parse[f64]('2.5') == 2.5
	assert parse[f32]('2.5') == f32(2.5)
}
