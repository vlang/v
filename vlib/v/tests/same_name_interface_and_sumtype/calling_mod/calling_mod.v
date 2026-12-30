module calling_mod

import selecting_mod
import sum_mod { Error, Mixed }

pub type Input = bool | int | string

// kept_types reports whether the defaults of a generic struct keep the types that the file of the
// struct selects, although this file selects another type with one of these names.
pub fn kept_types() bool {
	holder := selecting_mod.GenericHolder[int]{}
	return Mixed{} is string && holder.mixed.len == 2 && holder.mixed[1] is int
}

// empty_error_is_string reports whether `Error{}` is the selected sum type and not the builtin
// struct, in a branch that is compiled once for each of its types.
pub fn empty_error_is_string(input Input) bool {
	match input {
		int, string {
			value := Error{}
			return value is string
		}
		bool {
			return false
		}
	}
}

// kept_types_of_rows is kept_types for the missing elements of an array.
pub fn kept_types_of_rows() bool {
	rows := []selecting_mod.Row{len: 1}
	return rows[0].mixed.len == 2 && rows[0].mixed[1] is int
}

// kept_types_of_nested is kept_types for a default inside another one.
pub fn kept_types_of_nested() bool {
	nested := selecting_mod.NestedHolder[string]{}
	return nested.inner.mixed.len == 2 && nested.inner.mixed[1] is int && nested.inner.value.n == 7
}

// zero returns the zero value of T, which can have a field of the builtin Error.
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
