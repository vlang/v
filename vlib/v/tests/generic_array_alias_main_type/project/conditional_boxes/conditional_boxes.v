module conditional_boxes

pub struct ConditionalBox[T] {
pub:
	value  T
	marker int
}

pub type ConditionalBoxes[T] = []ConditionalBox[T]

// make wraps a value in this module's generic box.
pub fn make[T](value T) ConditionalBox[T] {
	return ConditionalBox[T]{ value: value, marker: 41 }
}

// many returns this module's generic array alias.
pub fn many[T](value T) ConditionalBoxes[T] {
	return [make(value)]
}
