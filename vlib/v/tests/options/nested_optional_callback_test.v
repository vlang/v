fn unavailable[T]() !T {
	return error('unavailable')
}

fn test_result_with_optional_callback_payload() {
	if _ := unavailable[?fn (int) int]() {
		assert false
	} else {
		assert err.msg() == 'unavailable'
	}
}
