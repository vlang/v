module points

pub struct Point {
pub:
	x int
	y int
}

pub fn (a Point) == (b Point) bool {
	return a.x == b.x
}

pub fn same[T](a T, b T) bool {
	return a == b
}

pub fn differ[T](a T, b T) bool {
	return a != b
}
