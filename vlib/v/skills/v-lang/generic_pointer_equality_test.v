struct PointerValue {
	value int
}

fn equal_values[T](a T, b T) bool {
	return a == b
}

fn equal_references[T](a &T, b &T) bool {
	return a == b
}

fn test_generic_pointer_value_and_reference_equality() {
	a := &PointerValue{42}
	b := &PointerValue{42}
	assert a == b
	assert equal_values(a, b)
	assert !equal_references(a, b)
}
