module veb

fn test_negative_body_limit_panics_and_names_the_value() {
	defer {
		message := recover() or { panic('expected a body_limit panic') }
		assert message == 'veb.body_limit: invalid max_bytes `-1`, it should be 0 or a positive number of bytes'
	}
	_ = body_limit[Context](-1)
}
