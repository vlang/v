// Regression test for comptime enum folding of narrow integer arithmetic.
// Folding must preserve the widening that runtime codegen applies (C
// integer promotion): sub-int operands (u8/i8/u16/i16) do not wrap before
// an explicit widening or a wider outer operand, while int-rank narrow
// operands (u32/i32) wrap at the operand type (see issue #29393).

enum WidenU8AsU32 as u32 {
	narrow_sum  = u8(250) + u8(10)
	narrow_diff = u8(10) - u8(1)
	narrow_prod = u8(200) * u8(2)
}

enum WidenI64Cast as i64 {
	cast_sum  = i64(u8(250) + u8(10))
	cast_diff = i64(u8(1) - u8(10))
	cast_prod = i64(u8(200) * u8(2))
}

enum WidenOuterU16 as u16 {
	nested_sum = (u8(250) + u8(10)) + u16(300)
}

enum WrapU32AsI64 as i64 {
	wrapped_sum  = i64(u32(4000000000) + u32(1000000000))
	wrapped_diff = i64(u32(1) - u32(2))
}

enum WrapI32AsI64 as i64 {
	wrapped_sum = i64(i32(2000000000) + i32(2000000000))
}

fn test_main() {
	// Sub-int operands promote to int at runtime: no wrapping.
	assert int(WidenU8AsU32.narrow_sum) == 260
	assert int(WidenU8AsU32.narrow_sum) == int(u32(u8(250) + u8(10)))
	assert int(WidenU8AsU32.narrow_diff) == 9
	assert int(WidenU8AsU32.narrow_prod) == 400
	// Explicit widening sees the unwrapped value.
	assert i64(WidenI64Cast.cast_sum) == 260
	assert i64(WidenI64Cast.cast_sum) == i64(u8(250) + u8(10))
	assert i64(WidenI64Cast.cast_diff) == -9
	assert i64(WidenI64Cast.cast_prod) == 400
	// A wider outer operand sees the unwrapped inner value.
	assert int(WidenOuterU16.nested_sum) == 560
	assert int(WidenOuterU16.nested_sum) == int((u8(250) + u8(10)) + u16(300))
	// Int-rank narrow operands wrap before widening, matching runtime.
	assert i64(WrapU32AsI64.wrapped_sum) == 705032704
	assert i64(WrapU32AsI64.wrapped_sum) == i64(u32(4000000000) + u32(1000000000))
	assert i64(WrapU32AsI64.wrapped_diff) == i64(4294967295)
	assert i64(WrapU32AsI64.wrapped_diff) == i64(u32(1) - u32(2))
	assert i64(WrapI32AsI64.wrapped_sum) == -294967296
	assert i64(WrapI32AsI64.wrapped_sum) == i64(i32(2000000000) + i32(2000000000))
}
