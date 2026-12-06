@[noinline]
fn divide_and_remainder_of_small_values(divisor i32) (i8, i8) {
	mut quotient := i8(-20)
	mut remainder := i8(-20)
	quotient /= divisor
	remainder %= divisor
	return quotient, remainder
}

struct CompoundDivisionValues {
mut:
	quotient u8
}

@[noinline]
fn divide_compound_field_and_array(divisor u32) (u8, u8) {
	mut value := CompoundDivisionValues{ quotient: 20 }
	mut array := [u8(20)]!
	value.quotient /= divisor
	array[0] %= divisor
	return value.quotient, array[0]
}

@[noinline]
fn divide_small_signed_by_wide_unsigned(divisor u32) (i8, i8) {
	mut quotient := i8(-20)
	mut remainder := i8(-20)
	quotient /= divisor
	remainder %= divisor
	return quotient, remainder
}

fn test_compound_division_and_remainder_keep_a_wider_divisor() {
	quotient, remainder := divide_and_remainder_of_small_values(257)
	assert quotient == 0
	assert remainder == -20
	field, element := divide_compound_field_and_array(257)
	assert field == 0
	assert element == 20
	mixed_quotient, mixed_remainder := divide_small_signed_by_wide_unsigned(257)
	assert mixed_quotient == -2
	assert mixed_remainder == -18
}

@[noinline]
fn add_narrow_float(value f64, amount f32) f64 {
	mut result := value
	result += amount
	return result
}

@[noinline]
fn add_wide_float(value f32, amount f64) f32 {
	mut result := value
	result += amount
	return result
}

fn test_compound_float_assignment_uses_the_wider_precision() {
	assert add_narrow_float(1.25, 3.5) == 4.75
	assert add_wide_float(16777216.0, -16777215.75) == 0.25
}
