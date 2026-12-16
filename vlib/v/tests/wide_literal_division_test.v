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
