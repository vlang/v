module comptime_zero_collision

// Doc has the name of a type of the program that calls these functions, and other fields.
pub struct Doc {
pub:
	root int = 7
}

pub struct Wrap[T] {
pub mut:
	value T
}

pub struct Pair[A, B] {
pub:
	a A
	b B
}

pub fn new_value[T]() &T {
	return $new(T)
}

pub fn zero_fixed_array[T]() [2]T {
	return $zero([2]T)
}

pub fn zero_option[T]() ?T {
	return $zero(?T)
}

pub fn zero_map_with_value[T](value T) map[string]T {
	mut values := $zero(map[string]T)
	values['a'] = value
	return values
}

pub fn zero_array_with_default[T]() []T {
	mut values := $zero([]T)
	values << T{}
	return values
}

pub fn new_array_with_default[T]() &[]T {
	mut values := $new([]T)
	values << T{}
	return values
}

pub fn zero_pointee_is[P, T](expected T) bool {
	value := $zero(P.pointee_type)
	return value == expected
}

pub fn zero_element_is[L, T](expected T) bool {
	value := $zero(L.element_type)
	return value == expected
}

// zero_own_doc also has an operand that names a type itself, which is the one of this module.
pub fn zero_own_doc[T]() (T, Doc) {
	return $zero(T), $zero(Doc)
}

pub fn zero_pair_own_root[T]() int {
	pair := $zero(Pair[T, Doc])
	return pair.b.root
}

pub fn zero_wrap[T]() Wrap[T] {
	return $zero(Wrap[T])
}

pub fn new_wrap[T]() &Wrap[T] {
	return $new(Wrap[T])
}

pub fn wrap_literal[T]() Wrap[T] {
	return Wrap[T]{}
}

pub fn zero_typeof[T]() T {
	return $zero(typeof[T]())
}

pub fn new_typeof[T]() &T {
	return $new(typeof[T]())
}

pub fn zero_typeof_array_with_zero[T]() []T {
	mut values := $zero(typeof[[]T]())
	values << $zero(typeof[T]())
	return values
}

pub fn zero_typeof_wrap[T]() Wrap[T] {
	return $zero(typeof[Wrap[T]]())
}

pub fn zero_typeof_pair[T]() Pair[T, Doc] {
	return $zero(typeof[Pair[T, Doc]]())
}

pub fn zero_pair[T]() Pair[T, Doc] {
	return $zero(Pair[T, Doc])
}

pub fn text[T](value T) string {
	return '${value}'
}

pub fn wrap_text[T](value T) string {
	wrap := Wrap[T]{value}
	return '${wrap}'
}

pub fn map_text[T](value T) string {
	wrap := Wrap[map[string]T]{
		value: {
			'a': value
		}
	}
	return '${wrap}'
}
