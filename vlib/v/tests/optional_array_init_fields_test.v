fn test_optional_array_initializer_fields() {
	values := ?[]int{ len: 3, cap: 5, init: 10 }
	payload := values or { panic('missing array') }
	assert payload == [10, 10, 10]
	assert payload.cap >= 5

	absent := ?[]int{}
	assert absent == none
	empty := ?[]int{ len: 0 }
	assert empty != none
}
