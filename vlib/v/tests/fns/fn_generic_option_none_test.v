fn test[T](x T, b ?T) {
}

fn test_main() {
	test[int](123, none)
}

fn require_payload[T](value ?T) !T {
	return value or { return error('missing') }
}

fn test_generic_option_and_result_with_same_payload() {
	assert require_payload[string]('ok')! == 'ok'
	if _ := require_payload[string](none) {
		assert false
	} else {
		assert err.msg() == 'missing'
	}
}
