module struct_mod

// Every type here except Code and Level has a namesake in `sum_mod`, most of them a sum type.

pub struct Any {
pub:
	n int = 7
}

// Shape has a namesake in the main module, with another method.
pub interface Shape {
	area() int
}

// Number has a namesake in the main module that is another type.
pub type Number = int

pub type Choice = int | string

pub type Mixed = int | string

pub type Items = []int

pub type Names = map[string]int

pub struct Part {
pub:
	n int = 3
}

pub struct Box[T] {
pub:
	value T
	size  int = 9
}

// Code has a namesake in the main module only.
pub type Code = int | string

pub type Level = int

pub fn (l Level) str() string {
	return 'level ${int(l)}'
}
