module tree

pub struct Node[T] {
pub:
	name     string
	value    T
	children []Node[T]
}

pub fn make[T](value T, name string) Node[T] {
	return Node[T]{ name: 'root', children: [Node[T]{ name: name, value: value }] }
}

pub fn equal[T](a Node[T], b Node[T]) bool { return a == b }
