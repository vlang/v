@[noinline]
fn divide_wide_literal(x u32) i64 {
	value := 4294967296 / x
	assert typeof(value).name == 'i64'
	return value
}

@[noinline]
fn remainder_wide_literal(x u32) i64 {
	return 4294967297 % x
}

@[noinline]
fn divide_by_wide_literal(x u32) i64 {
	return x / 4294967296
}

@[noinline]
fn divide_by_signed_wide_literal(x i32) i64 {
	return x / 4294967297
}

@[noinline]
fn remainder_by_wide_literal(x i32) i64 {
	return x % 4294967297
}

@[noinline]
fn divide_negative_wide_literal(x i32) i64 {
	return -4294967296 / x
}

@[noinline]
fn remainder_hex_wide_literal(x u32) i64 {
	return 0x1_0000_0001 % x
}

fn test_wide_literal_division_and_remainder() {
	assert divide_wide_literal(7) == 613566756
	assert divide_wide_literal(1) == 4294967296
	assert remainder_wide_literal(7) == 5
	assert divide_by_wide_literal(7) == 0
	assert divide_by_signed_wide_literal(7) == 0
	assert remainder_by_wide_literal(-7) == -7
	assert divide_negative_wide_literal(7) == -613566756
	assert remainder_hex_wide_literal(7) == 5
}

fn take_u32(x u32) u32 {
	return x
}

fn test_in_range_literal_keeps_32_bit_operand_type() {
	x := u32(7)
	a := x * 2654435761
	assert typeof(a).name == 'u32'
	assert take_u32(a) == 1401181143
	b := u32(7) * 2654435761
	assert typeof(b).name == 'u32'
	assert b == 1401181143
	c := u32(10) * 3000000000
	assert typeof(c).name == 'u32'
	assert c == 4230196224
	y := i32(-3)
	d := y * 2147483647
	assert typeof(d).name == 'i32'
	assert d == -2147483645
	e := x / 4294967295
	assert typeof(e).name == 'u32'
	assert e == 0
	f := i32(7) / 2147483648
	assert typeof(f).name == 'i64'
	assert f == 0
}
