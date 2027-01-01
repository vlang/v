module mut_scalar_param

// combine adds `b` to `a`, and returns the sum of both.
pub fn combine[T](mut a T, b T) T {
	a = a + b
	return b + a
}

// same reports whether `a` and `b` are equal in both operand orders.
pub fn same[T](mut a T, b T) bool {
	return a == b && b == a
}
