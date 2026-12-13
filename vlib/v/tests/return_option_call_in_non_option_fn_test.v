import strconv

fn fallback_number() i64 {
	return -1
}

fn parse_number(input string) i64 {
	return strconv.atoi64(input) or { fallback_number() }
}

fn test_return_option_call_in_non_option_fn() {
	assert parse_number('12345678901') == i64(12345678901)
	assert parse_number('invalid') == -1
}
