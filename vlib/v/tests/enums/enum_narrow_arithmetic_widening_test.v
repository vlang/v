// Regression test for comptime enum folding of narrow integer arithmetic.
// `+`, `-` and `*` on two operands of the same sized integer type
// (u8/i8/u16/i16/u32/i32) wrap in that type at run time, so the folded enum
// value must wrap too, before an explicit widening or a wider outer operand
// (see issue #29393).

enum WrapU8AsU32 as u32 {
	narrow_sum  = u8(250) + u8(10)
	narrow_diff = u8(10) - u8(1)
	narrow_prod = u8(200) * u8(2)
}

enum WrapI64Cast as i64 {
	cast_sum  = i64(u8(250) + u8(10))
	cast_diff = i64(u8(1) - u8(10))
	cast_prod = i64(u8(200) * u8(2))
}

enum WrapOuterU16 as u16 {
	nested_sum = (u8(250) + u8(10)) + u16(300)
}

enum WrapSmallSigned as i64 {
	i8_sum   = i64(i8(100) + i8(100))
	i16_prod = i64(i16(300) * i16(300))
	u16_diff = i64(u16(1) - u16(2))
}

enum WrapU32AsI64 as i64 {
	wrapped_sum  = i64(u32(4000000000) + u32(1000000000))
	wrapped_diff = i64(u32(1) - u32(2))
}

enum WrapI32AsI64 as i64 {
	wrapped_sum = i64(i32(2000000000) + i32(2000000000))
}

fn test_u8_operands_wrap() {
	assert int(WrapU8AsU32.narrow_sum) == 4
	assert int(WrapU8AsU32.narrow_sum) == int(u32(u8(250) + u8(10)))
	assert int(WrapU8AsU32.narrow_diff) == 9
	assert int(WrapU8AsU32.narrow_prod) == 144
	assert int(WrapU8AsU32.narrow_prod) == int(u32(u8(200) * u8(2)))
	// An explicit widening sees the wrapped value.
	assert i64(WrapI64Cast.cast_sum) == 4
	assert i64(WrapI64Cast.cast_sum) == i64(u8(250) + u8(10))
	assert i64(WrapI64Cast.cast_diff) == 247
	assert i64(WrapI64Cast.cast_diff) == i64(u8(1) - u8(10))
	assert i64(WrapI64Cast.cast_prod) == 144
	assert i64(WrapI64Cast.cast_prod) == i64(u8(200) * u8(2))
	// A wider outer operand sees the wrapped inner value.
	assert int(WrapOuterU16.nested_sum) == 304
	assert int(WrapOuterU16.nested_sum) == int((u8(250) + u8(10)) + u16(300))
}

fn test_small_signed_and_u16_operands_wrap() {
	assert i64(WrapSmallSigned.i8_sum) == -56
	assert i64(WrapSmallSigned.i8_sum) == i64(i8(100) + i8(100))
	assert i64(WrapSmallSigned.i16_prod) == 24464
	assert i64(WrapSmallSigned.i16_prod) == i64(i16(300) * i16(300))
	assert i64(WrapSmallSigned.u16_diff) == 65535
	assert i64(WrapSmallSigned.u16_diff) == i64(u16(1) - u16(2))
}

fn test_int_rank_operands_wrap() {
	assert i64(WrapU32AsI64.wrapped_sum) == 705032704
	assert i64(WrapU32AsI64.wrapped_sum) == i64(u32(4000000000) + u32(1000000000))
	assert i64(WrapU32AsI64.wrapped_diff) == i64(4294967295)
	assert i64(WrapU32AsI64.wrapped_diff) == i64(u32(1) - u32(2))
	assert i64(WrapI32AsI64.wrapped_sum) == -294967296
	assert i64(WrapI32AsI64.wrapped_sum) == i64(i32(2000000000) + i32(2000000000))
}

fn test_comptime_values_wrap() {
	mut values := []i64{}
	$for v in WrapI64Cast.values {
		values << i64(v.value)
	}
	assert values == [i64(4), 247, 144]
	mut small := []i64{}
	$for v in WrapSmallSigned.values {
		small << i64(v.value)
	}
	assert small == [i64(-56), 24464, 65535]
}
