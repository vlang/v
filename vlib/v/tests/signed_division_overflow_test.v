@[noinline]
fn check_signed_division[T](value T, divisor T, quotient T, remainder T) {
	assert value / divisor == quotient
	assert value % divisor == remainder
	mut q := value
	mut r := value
	q /= divisor
	r %= divisor
	assert q == quotient
	assert r == remainder
}

fn test_signed_division_overflow_wraps() {
	check_signed_division[int](min_int, -1, min_int, 0)
	check_signed_division[i32](min_i32, -1, min_i32, 0)
	check_signed_division[i64](min_i64, -1, min_i64, 0)
	check_signed_division[int](7, -1, -7, 0)
	check_signed_division[int](-7, 3, -2, -1)
}

@[noinline]
fn array_division(divisor i64) []i64 {
	mut values := [min_i64, min_i64]
	values[0] /= divisor
	values[1] %= divisor
	return values
}

@[direct_array_access; noinline]
fn direct_array_division(divisor i64) []i64 {
	mut values := [min_i64, min_i64]
	values[0] /= divisor
	values[1] %= divisor
	return values
}

fn test_array_compound_division_wraps() {
	assert array_division(-1) == [min_i64, i64(0)]
	assert direct_array_division(-1) == [min_i64, i64(0)]
}

@[noinline]
fn fixed_division(mut values [2]i64, divisor i64) {
	values[0] /= divisor
	values[1] %= divisor
}

fn test_fixed_array_parameter_division_wraps() {
	mut values := [min_i64, min_i64]!
	fixed_division(mut values, -1)
	assert values[0] == min_i64
	assert values[1] == 0
}
