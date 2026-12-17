module sum_cast_main_arg

pub struct Leaf[T] {
pub:
	value T
}

pub struct Split {}

pub type Node[T] = Leaf[T] | Split

pub struct LocalView {
pub:
	x int
}

// leaf constructs the generic payload variant in this module.
pub fn leaf[T](value T) Node[T] {
	return Node[T](Leaf[T]{
		value: value
	})
}

// split constructs the non-generic variant of the specialized sum.
pub fn split[T]() Node[T] {
	return Node[T](Split{})
}

// repeated constructs sum values in an array initializer.
pub fn repeated[T](value T) []Node[T] {
	return []Node[T]{len: 2, init: Node[T](Leaf[T]{ value: value })}
}

// replaced assigns a generic payload into an existing sum array.
pub fn replaced[T](value T) []Node[T] {
	mut result := []Node[T]{len: 2, init: Node[T](Split{})}
	result[1] = Node[T](Leaf[T]{ value: value })
	return result
}

// local_leaf uses this module's own concrete type argument.
pub fn local_leaf() Node[LocalView] {
	return Node[LocalView](Leaf[LocalView]{ value: LocalView{ x: 42 } })
}
