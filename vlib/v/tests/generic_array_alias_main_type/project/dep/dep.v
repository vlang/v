module dep

pub struct Box[T] {
pub:
	value T
}

// box wraps value in this module's generic Box.
pub fn box[T](value T) Box[T] {
	return Box[T]{ value: value }
}

// first returns the first argument without changing its caller-owned type.
pub fn first[T, U](value T, unused U) T {
	return value
}
