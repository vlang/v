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
