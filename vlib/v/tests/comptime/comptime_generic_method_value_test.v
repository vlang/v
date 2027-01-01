struct GenericMethodHolder[T] {
	value T
}

fn (h GenericMethodHolder[T]) names[U](_ U) string {
	return '${T.name},${U.name}'
}

struct ComptimeFieldsOwner {
	a int
	b string
}

fn test_generic_method_value_in_comptime_fields_loop() {
	h := GenericMethodHolder[string]{'q'}
	mut names := []string{}
	$for field in ComptimeFieldsOwner.fields {
		f := h.names[int]
		names << '${field.name} ${f(1)}'
	}
	assert names == ['a string,int', 'b string,int']
}

fn test_generic_method_value_in_comptime_methods_loop() {
	h := GenericMethodHolder[string]{'q'}
	mut names := []string{}
	$for method in GenericMethodHolder[string].methods {
		f := h.names[int]
		names << '${method.name} ${f(1)}'
	}
	assert names == ['names string,int']
}
