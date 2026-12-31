// A generic static type method used as a value with its type arguments,
// `Row.kind[int]`, as a generic function value is: V1 crashed on it or took it
// for an index, and the C backend emitted the unspecialized declaration.
struct Row {}

fn Row.kind[A]() string {
	return A.name
}

fn Row.pair[A, B]() string {
	return '${A.name},${B.name}'
}

fn take[T]() string {
	f := Row.kind[T]
	return f()
}

fn test_generic_static_method_value() {
	f := Row.kind[int]
	assert f() == 'int'
	g := Row.kind[string]
	assert g() == 'string'
	p := Row.pair[int, string]
	assert p() == 'int,string'
}

fn test_generic_static_method_value_in_generic_function() {
	assert take[int]() == 'int'
}

fn call_with(f fn () string) string {
	return f()
}

fn test_generic_static_method_value_is_passed_as_a_function() {
	assert call_with(Row.kind[int]) == 'int'
}
