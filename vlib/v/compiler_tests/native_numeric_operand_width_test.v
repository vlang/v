// Run this regression with the C backend and the host's amd64 or arm64 backend.
module main

const literal_logical_shift = -16 >>> 3
const wide_logical_shift = i64(-16) >>> 3
const small_logical_shift = i8(-16) >>> 3

@[noinline]
fn numeric_logical_shift(value i32, amount u64) i32 {
	mut result := value
	result >>>= amount
	return result
}

@[noinline]
fn numeric_small_shift(value i8, amount u64) i8 {
	mut result := value
	result >>>= amount
	return result
}

@[noinline]
fn numeric_small_expression(value i8, amount u64) u8 {
	return value >>> amount
}

@[noinline]
fn numeric_literal_shift(amount u64) u32 {
	// The literal is an `int`, which has the width of a pointer.
	return u32(-16 >>> amount)
}

@[noinline]
fn numeric_arithmetic_shift(value i32, amount u64) i32 {
	return value >> amount
}

@[noinline]
fn numeric_divided(divisor i32) i8 {
	mut result := i8(20)
	result /= divisor
	return result
}

@[noinline]
fn numeric_remainder(divisor i32) i8 {
	mut result := i8(20)
	result %= divisor
	return result
}

@[noinline]
fn numeric_added(amount f32) f64 {
	mut result := f64(1.25)
	result += amount
	return result
}

@[noinline]
fn numeric_multiplied(amount f64) f32 {
	mut result := f32(1.25)
	result *= amount
	return result
}

struct NumericOperandBox {
mut:
	value i8
	total f64
}

@[noinline]
fn numeric_mut_divide(mut box NumericOperandBox, divisor i32) {
	box.value /= divisor
}

fn test_numeric_shift_operand_width_and_full_count() {
	assert numeric_logical_shift(-16, 3) == 536870910
	assert numeric_logical_shift(-16, u64(1) << 32) == 0
	assert numeric_small_shift(-16, 3) == 30
	assert numeric_small_shift(-16, 256) == 0
	assert numeric_small_expression(-16, 3) == 30
	assert numeric_small_expression(-16, 8) == 0
	assert numeric_literal_shift(3) == $if x64 { u32(4294967294) } $else { u32(536870910) }
	assert numeric_literal_shift(64) == 0
	assert literal_logical_shift == $if x64 { 2305843009213693950 } $else { 536870910 }
	assert wide_logical_shift == u64(2305843009213693950)
	assert small_logical_shift == 30
	assert numeric_arithmetic_shift(-16, 3) == -2
	assert numeric_arithmetic_shift(-16, 32) == 0
}

fn test_numeric_compound_assignment_promotes_before_converting_back() {
	assert numeric_divided(257) == 0
	assert numeric_remainder(257) == 20
	assert numeric_added(3.5) == 4.75
	assert numeric_multiplied(3.5) == f32(4.375)
	mut value := NumericOperandBox{ value: 20 }
	numeric_mut_divide(mut value, 257)
	assert value.value == 0
	divisor := i32(257)
	amount := f32(3.5)
	mut box := NumericOperandBox{ value: 20, total: 1.25 }
	box.value /= divisor
	box.total += amount
	assert box.value == 0
	assert box.total == 4.75
	mut values := [i8(20)]!
	values[0] /= divisor
	assert values[0] == 0
	mut pointed := i8(20)
	pointer := &pointed
	unsafe { *pointer /= divisor }
	assert pointed == 0
}
