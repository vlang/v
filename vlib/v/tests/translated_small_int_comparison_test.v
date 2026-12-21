@[translated]
module main

// https://github.com/vlang/v/issues/34827
// In a translated file the operands of a comparison are C-promoted, so the
// sum of two 8/16 bit values must not be truncated back to their type first.
fn over_u8(b u8) bool {
	return b + b > 300
}

fn over_i8(s i8) bool {
	return s + s > 150
}

fn over_u16(w u16) bool {
	return w + w > 70000
}

fn test_small_int_sum_in_comparison_keeps_c_promotion() {
	assert over_u8(200)
	assert over_i8(100)
	assert over_u16(40000)
}
