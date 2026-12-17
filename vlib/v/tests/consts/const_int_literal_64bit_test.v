// Constants built only from integer literals have the 64-bit `int` type, like the same
// expression computed at runtime.
const negative_shift = -1 << 40
const complement_shift = ~83221 << 22
const nested_shift = (1 << 20) << 20
const sign_bit_shift = 1 << 63
const right_shift_past_32 = 65536 >> 40
const right_shift_of_wide = (75675 << 56) >> 29
const wide_shift_divided = (3 << 62) / -201197276
const xor_product = (65536 ^ 6) * ~2147483647
const complement_sum = ~(46341 | 2147483647) + (2147483647 ^ 9) / -65536

fn id(x int) int {
	return x
}

fn test_literal_shifts_are_64_bit_in_constants() {
	assert negative_shift == -1099511627776
	assert complement_shift == -349058367488
	assert nested_shift == 1099511627776
	assert sign_bit_shift == min_i64
	assert right_shift_past_32 == 0
	assert right_shift_of_wide == -13555990528
	assert wide_shift_divided == 22921214989
	assert negative_shift == id(-1) << 40
	assert right_shift_past_32 == id(65536) >> 40
}

fn test_literal_arithmetic_with_bitwise_operands_is_64_bit() {
	assert xor_product == -140750373257216
	assert complement_sum == -2147516415
	runtime_product := (65536 ^ 6) * ~2147483647
	assert runtime_product == -140750373257216
	assert id((65536 ^ 6) * ~2147483647) == -140750373257216
	runtime_sum := ~(46341 | 2147483647) + (2147483647 ^ 9) / -65536
	assert runtime_sum == -2147516415
}
