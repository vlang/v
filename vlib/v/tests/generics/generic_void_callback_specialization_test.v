fn call_void_callback[T](callback fn () T) int {
	$if T is void {
		callback()
		return 0
	} $else {
		return int(callback())
	}
}

fn forward_void_callback[T](callback fn () T) int {
	return call_void_callback[T](callback)
}

fn no_callback_result() {}

fn test_explicit_void_callback_specialization() {
	assert call_void_callback[void](no_callback_result) == 0
	assert call_void_callback(no_callback_result) == 0
	assert call_void_callback[int](fn () int {
		return 5
	}) == 5
}

fn test_forwarded_void_callback_specialization() {
	assert forward_void_callback[void](no_callback_result) == 0
	assert forward_void_callback[int](fn () int {
		return 7
	}) == 7
}

fn test_void_specialization_as_function_value() {
	callback := call_void_callback[void]
	assert callback(no_callback_result) == 0
}
