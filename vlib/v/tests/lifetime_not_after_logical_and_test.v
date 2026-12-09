fn test_lifetime_not_after_logical_and() {
	p := ['a b', 'c d']
	ok := 'a b' in p && 'c d' in p
	assert ok
}

// `&&` is also a double reference type prefix, so its lifetime is not a string.
fn deref['a](p &&'a int) int {
	return unsafe { **p }
}

// Whitespace or a comment between the reference prefix and its lifetime does
// not turn `&&` into the logical operator.
fn deref_spaced['a](p &&'a int) int {
	return unsafe { **p }
}

fn deref_commented['a](p &&'a int /* annotation */
) int {
	return unsafe { **p }
}

fn test_lifetime_after_double_reference() {
	value := 7
	pointer := &value
	assert deref(&pointer) == 7
	assert deref_spaced(&pointer) == 7
	assert deref_commented(&pointer) == 7
}
