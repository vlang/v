import math

fn test_checked_cast_in_range() {
	assert math.checked_cast[i64, u32](i64(70000)) or { 0 } == 70000
	assert math.checked_cast[i32, i64](i32(-5)) or { 0 } == -5
	assert math.checked_cast[u64, int](u64(5000000000)) or { 0 } == 5000000000
	assert math.checked_cast[u8, u64](u8(200)) or { 0 } == 200
	assert math.checked_cast[i16, i16](i16(-123)) or { 0 } == -123
}

fn test_checked_cast_at_the_boundary() {
	assert math.checked_cast[u64, u8](u64(255)) or { 0 } == 255
	assert math.checked_cast[i64, u8](i64(0)) or { 1 } == 0
	assert math.checked_cast[i64, i8](i64(-128)) or { 0 } == -128
	assert math.checked_cast[i64, i8](i64(127)) or { 0 } == 127
	assert math.checked_cast[u32, i64](max_u32) or { 0 } == max_u32
}

fn test_checked_cast_one_past_the_boundary() {
	assert math.checked_cast[u64, u8](u64(256)) == none
	assert math.checked_cast[i64, i8](i64(128)) == none
	assert math.checked_cast[i64, i8](i64(-129)) == none
	assert math.checked_cast[u64, int](max_u64) == none
	assert math.checked_cast[u64, u32](u64(max_u32) + 1) == none
}

fn test_checked_cast_negative_to_unsigned() {
	assert math.checked_cast[i64, u32](i64(-1)) == none
	assert math.checked_cast[i32, u64](i32(-1)) == none
	assert math.checked_cast[i8, u8](i8(-1)) == none
	assert math.checked_cast[int, u64](int(-42)) == none
}
