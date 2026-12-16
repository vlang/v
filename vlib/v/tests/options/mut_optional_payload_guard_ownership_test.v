// vtest vflags: -d ownership -gc none

fn borrow(mut words ?[]string) &[]string {
	if mut values := words {
		return &values
	}
	panic('missing words')
}

fn borrowed_literal() &[]string {
	return borrow(mut ['hello', 'world'])
}

fn test_mut_optional_payload_guard() {
	saved := borrowed_literal()
	assert saved.len == 2
	assert (*saved)[0] == 'hello'
}

fn push_guard(mut words ?[]string) {
	if mut values := words {
		values << 'again'
	}
}

fn count_guard(mut words ?[]string) int {
	if values := words {
		return values.len
	}
	return 0
}

fn test_guard_keeps_caller_array_alive() {
	mut words := ['hello', 'world']
	for i in 0 .. 2 {
		push_guard(mut words)
		assert count_guard(mut words) == 3 + i
		assert words[0] == 'hello'
		assert words[2 + i] == 'again'
	}
}
