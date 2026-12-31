module selecting_mod

import struct_mod { Any, Code, Mixed, Number, Part, Shape }

// Holder has a default that names a selectively imported struct.
pub struct Holder {
pub:
	value Any = Any{}
}

// GenericHolder is Holder with a type parameter.
pub struct GenericHolder[T] {
pub:
	item  T
	value Any     = Any{}
	mixed []Mixed = []Mixed{len: 2, init: Mixed{}}
}

// new_mixed returns the empty value of a selectively imported sum type.
pub fn new_mixed() Mixed {
	return Mixed{}
}

// new_part returns the empty value of a selectively imported struct.
pub fn new_part() Part {
	return Part{}
}

// zero returns the zero value of T, which can be a type of the caller named like
// one that this file selects.
pub fn zero[T]() T {
	return T{}
}

// filled returns an array of two `T{}`.
pub fn filled[T]() []T {
	return []T{len: 2, init: T{}}
}

// missing returns an array with two missing elements.
pub fn missing[T]() []T {
	return []T{len: 2}
}

// named returns a map with a `T{}`.
pub fn named[T]() map[string]T {
	return {
		'a': T{}
	}
}

// area_of uses the selected interface and alias.
pub fn area_of(shape Shape) Number {
	return Number(shape.area())
}

// Row is Holder for an array.
pub struct Row {
pub:
	mixed []Mixed = []Mixed{len: 2, init: Mixed{}}
}

// NestedHolder has a default with a default of a generic struct.
pub struct NestedHolder[T] {
pub:
	item  T
	inner GenericHolder[int] = GenericHolder[int]{}
}

// Slot has a field of the type of its parameter.
pub struct Slot[T] {
pub:
	item T
	size int = 6
}

// SlotHolder has a default with the type argument of the caller.
pub struct SlotHolder[T] {
pub:
	slot Slot[T] = Slot[T]{}
}

// code_is_int reports whether a value of the selected Code is an int.
pub fn code_is_int(code Code) bool {
	return code is int
}
