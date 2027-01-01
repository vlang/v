module operatorcalls

// Point declares no operator methods: a caller's `Point` has its own.
pub struct Point {
pub:
	name string
}

// less_than_sum asks whether `a + b < a || b < a + b`.
pub fn less_than_sum[T](a T, b T) bool {
	return a + b < a || b < a + b
}

// compare compares two values.
pub fn compare[T](a T, b T) bool {
	return a < b
}
