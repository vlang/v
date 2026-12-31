fn invoke[T](callback fn () T) bool {
	$if T is void {
		callback()
		return true
	} $else {
		_ = callback()
		return false
	}
}

fn without_result() {}

fn test_void_callback_selects_the_void_branch() {
	assert invoke[void](without_result)
	assert invoke(without_result)
	assert !invoke[int](fn () int {
		return 42
	})
}
