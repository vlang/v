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
