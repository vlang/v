interface EmptyAssertContext {}

struct OptionalAssertHolder {
	data ?EmptyAssertContext
}

struct AssertContextPayload {
	value int
}

fn test_optional_empty_interface_in_assertion() {
	assert OptionalAssertHolder{}.data == none
	present := OptionalAssertHolder{
		data: EmptyAssertContext(AssertContextPayload{ value: 42 })
	}
	assert present.data != none
}

fn test_printing_a_populated_optional_empty_interface() {
	wrapped := ?EmptyAssertContext(EmptyAssertContext(AssertContextPayload{ value: 42 }))
	println(wrapped)
	assert wrapped != none
}
