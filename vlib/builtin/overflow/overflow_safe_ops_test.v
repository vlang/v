// Checked arithmetic helpers must return the exact result when no overflow
// occurs, for each width and signedness.
module overflow

fn test_add_and_sub() {
	assert add_i8(1, 2) == i8(3)
	assert add_u8(1, 2) == u8(3)
	assert sub_i8(3, 2) == i8(1)
	assert add_i16(100, 200) == i16(300)
	assert add_u16(100, 200) == u16(300)
	assert sub_i16(300, 100) == i16(200)
	assert sub_u16(300, 100) == u16(200)
	assert add_i32(1000, 2000) == i32(3000)
	assert sub_i32(3000, 1000) == i32(2000)
	assert add_u64(1, 2) == u64(3)
	assert sub_u64(3, 2) == u64(1)
	assert add_int(2, 3) == 5
	assert sub_int(5, 3) == 2
}

fn test_mul() {
	assert mul_i8(2, 3) == i8(6)
	assert mul_u8(2, 3) == u8(6)
	assert mul_i16(2, 3) == i16(6)
	assert mul_u16(2, 3) == u16(6)
	assert mul_i32(2, 3) == i32(6)
	assert mul_u64(2, 3) == u64(6)
	assert mul_int(2, 3) == 6
}

fn test_neg_div_mod() {
	assert neg_i8(5) == i8(-5)
	assert neg_i16(5) == i16(-5)
	assert neg_i32(5) == i32(-5)
	assert neg_i64(5) == i64(-5)
	assert div_i8(6, 2) == i8(3)
	assert mod_i8(7, 2) == i8(1)
	assert div_i16(6, 2) == i16(3)
	assert mod_i16(7, 2) == i16(1)
	assert div_i32(6, 2) == i32(3)
	assert mod_i32(7, 2) == i32(1)
	assert mod_i64(7, 2) == i64(1)
}

fn test_shifts() {
	assert shl_i8(1, 2) == i8(4)
	assert shr_i8(8, 2) == i8(2)
	assert shl_u8(1, 2) == u8(4)
	assert shr_u8(8, 2) == u8(2)
	assert shl_i16(1, 2) == i16(4)
	assert shr_i16(8, 2) == i16(2)
	assert shl_u16(1, 2) == u16(4)
	assert shr_u16(8, 2) == u16(2)
	assert shl_i32(1, 2) == i32(4)
	assert shr_i32(8, 2) == i32(2)
	assert shl_u32(1, 2) == u32(4)
	assert shr_u32(8, 2) == u32(2)
	assert shl_i64(1, 2) == i64(4)
	assert shr_i64(8, 2) == i64(2)
	assert shl_u64(1, 2) == u64(4)
	assert shr_u64(8, 2) == u64(2)
}

fn test_float_ops() {
	assert add_f32(1.5, 2.5) == f32(4.0)
	assert sub_f32(3.5, 1.5) == f32(2.0)
	assert mul_f32(2.0, 3.0) == f32(6.0)
	assert add_f64(1.5, 2.5) == 4.0
	assert sub_f64(3.5, 1.5) == 2.0
	assert mul_f64(2.0, 3.0) == 6.0
}
