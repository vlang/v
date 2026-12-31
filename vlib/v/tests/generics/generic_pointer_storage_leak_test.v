fn witness_type_name[T](_ &T) string {
	return typeof[T]().name
}

fn direct_zero_witness[T](_ &T) string {
	mut pointee := $zero(T)
	return witness_type_name(&pointee)
}

fn direct_pointer_depth[T](_ &T) int {
	mut pointee := $zero(T)
	return witness_pointer_depth(&pointee)
}

fn witness_pointer_depth[T](witness &T) int {
	$if T is $pointer {
		return 1 + direct_pointer_depth(*witness)
	} $else {
		return 1
	}
}

fn test_generic_clone_does_not_leak_pointer_value_rvalues() {
	a := 0
	b := false
	p1 := &b
	assert direct_zero_witness(&a) == 'int'
	assert direct_zero_witness(&p1) == '&bool'
}

fn test_generic_nested_pointer_depth_preserves_indirection() {
	p1 := unsafe { &bool(nil) }
	p2 := &p1
	p3 := &p2
	assert direct_pointer_depth(p1) == 1
	assert direct_pointer_depth(p2) == 2
	assert direct_pointer_depth(p3) == 3
}
