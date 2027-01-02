module units

type Name = int

pub fn count[T](a T, b T) int {
	list := [a, b]
	return list.len
}

type Point = f64

pub fn sum[T](a T, b T) T {
	return a + b
}
