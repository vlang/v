module moneylib

pub fn combine[T](a T, b T) T {
	c := a + b
	return c - a
}
