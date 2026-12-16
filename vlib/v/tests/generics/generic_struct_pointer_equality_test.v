struct GenericPointerNode {
	value int
}

fn generic_pointer_equal[T](left T, right T) bool {
	return left == right
}

fn generic_pointer_not_equal[T](left T, right T) bool {
	return left != right
}

fn explicit_reference_equal[T](left &T, right &T) bool {
	return left == right
}

fn concrete_reference_equal(left &GenericPointerNode, right &GenericPointerNode) bool {
	return left == right
}

fn closure_pointer_equal[T](left T, right T) bool {
	compare := fn (a T, b T) bool {
		return a == b
	}
	return compare(left, right)
}

fn generic_pointer_contains[T](values []T, wanted T) bool {
	for value in values {
		if value == wanted {
			return true
		}
	}
	return false
}

fn test_generic_struct_pointer_equality_compares_values() {
	a := &GenericPointerNode{2}
	b := &GenericPointerNode{2}
	c := &GenericPointerNode{3}
	assert a == b
	assert generic_pointer_equal(a, b)
	assert generic_pointer_equal[&GenericPointerNode](a, b)
	assert !generic_pointer_equal(a, c)
	assert !generic_pointer_not_equal(a, b)
	assert generic_pointer_not_equal(a, c)
	assert closure_pointer_equal(a, b)
	assert !closure_pointer_equal(a, c)
	assert generic_pointer_contains([a], b)
	assert !generic_pointer_contains([a], c)
}

fn test_generic_struct_pointer_equality_handles_nil() {
	a := &GenericPointerNode{2}
	// Construct a nil pointer to check comparisons without dereferencing it.
	nil_node := unsafe { &GenericPointerNode(nil) }
	assert generic_pointer_equal(nil_node, nil_node)
	assert !generic_pointer_equal(a, nil_node)
	assert !generic_pointer_equal(nil_node, a)
	assert generic_pointer_not_equal(a, nil_node)
}

fn test_explicit_reference_parameters_keep_pointer_identity() {
	a := &GenericPointerNode{2}
	b := &GenericPointerNode{2}
	assert concrete_reference_equal(a, a)
	assert !concrete_reference_equal(a, b)
	assert explicit_reference_equal(a, a)
	assert !explicit_reference_equal(a, b)
}

struct GenericPointerWithEquality {
	key     int
	ignored int
}

fn (left &GenericPointerWithEquality) == (right &GenericPointerWithEquality) bool {
	return left.key == right.key
}

fn test_generic_struct_pointer_equality_keeps_overloaded_operators() {
	a := &GenericPointerWithEquality{1, 2}
	b := &GenericPointerWithEquality{1, 3}
	assert generic_pointer_equal(a, b)
	assert !generic_pointer_not_equal(a, b)
	assert explicit_reference_equal(a, b)
}
