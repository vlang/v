// vtest vflags: -check-overflow
module subtle

// Built with `-check-overflow`, the helpers return the values below.
fn test_helpers_run_with_overflow_checks() {
	assert constant_time_byte_eq(0, 0) == 1
	assert constant_time_byte_eq(1, 1) == 1
	assert constant_time_byte_eq(0, 255) == 0
	assert constant_time_eq(0, 0) == 1
	assert constant_time_eq(1, 2) == 0
	assert constant_time_eq(-1, -1) == 1
	assert constant_time_eq(-1, 1) == 0
	assert constant_time_select(1, 10, 20) == 10
	assert constant_time_select(0, 10, 20) == 20
	assert constant_time_less_or_eq(2, 3) == 1
	assert constant_time_less_or_eq(3, 3) == 1
	assert constant_time_less_or_eq(4, 3) == 0
	assert constant_time_compare([u8(1), 2, 3], [u8(1), 2, 3]) == 1
	assert constant_time_compare([u8(1), 2, 3], [u8(1), 2, 4]) == 0
	mut x := [u8(1), 2, 3]
	constant_time_copy(0, mut x, [u8(7), 8, 9])
	assert x == [u8(1), 2, 3]
	constant_time_copy(1, mut x, [u8(7), 8, 9])
	assert x == [u8(7), 8, 9]
}
