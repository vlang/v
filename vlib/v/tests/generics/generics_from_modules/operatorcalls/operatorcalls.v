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

// Size declares no operator methods: a caller's `Size` can be an alias of a type that does.
pub struct Size {
pub:
	name string
}

// Pair holds a computed value.
pub struct Pair[T] {
pub:
	value T
}

// sum_equals asks whether `a + b == c`.
pub fn sum_equals[T](a T, b T, c T) bool {
	return a + b == c
}

// differs_from_sum asks whether `c != a + b`.
pub fn differs_from_sum[T](a T, b T, c T) bool {
	return c != a + b
}

// pair_of_sum stores `a + b` in a field.
pub fn pair_of_sum[T](a T, b T) Pair[T] {
	return Pair[T]{a + b}
}

// sum_text interpolates `a + b`.
pub fn sum_text[T](a T, b T) string {
	return '${a + b}'
}

// doubled adds each value to itself.
pub fn doubled[T](values []T) []T {
	return values.map(it + it)
}

// traced_sum_equals compares the sum of the first two results of `next` with the third.
pub fn traced_sum_equals[T](next fn () T) bool {
	return next() + next() == next()
}
