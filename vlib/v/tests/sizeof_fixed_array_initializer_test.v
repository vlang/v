@[has_globals]
module main

__global sizeof_initializer_calls int

fn next_sizeof_initializer_value() u16 {
	sizeof_initializer_calls++
	return 7
}

fn test_sizeof_fixed_array_initializer_is_unevaluated() {
	assert sizeof([2]u16{init: next_sizeof_initializer_value()}) == 2 * sizeof(u16)
	assert sizeof_initializer_calls == 0
}
