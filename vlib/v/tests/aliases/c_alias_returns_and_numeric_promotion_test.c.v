import math

#include <stdlib.h>
#include <stddef.h>
#define v_result_handle size_t
#define v_result_make_handle(value) ((v_result_handle)(value))
#include <stdio.h>

@[heap; typedef]
struct C.div_t {
mut:
	quot i32
	rem  i32
}

type HeapDivision = C.div_t

type NestedHeapDivision = HeapDivision

fn heap_c_alias_result(value i32) !HeapDivision {
	mut result := HeapDivision{}
	result.quot = value
	result.rem = 7
	return result
}

fn heap_c_alias_option(value i32) ?HeapDivision {
	mut result := HeapDivision{}
	result.quot = value
	result.rem = 7
	return result
}

fn deferred_heap_c_alias_result(value i32, mut seen []i32) !NestedHeapDivision {
	defer { seen << value }
	mut result := NestedHeapDivision{}
	result.quot = value
	result.rem = 7
	return result
}

fn test_heap_c_alias_returns_preserve_struct_values() {
	mut seen := []i32{}
	for value in [i32(0), 42, -7] {
		result := heap_c_alias_result(value) or { panic(err) }
		assert result.quot == value
		assert result.rem == 7
		optional := heap_c_alias_option(value) or { panic('unexpected none') }
		assert optional.quot == value
		assert optional.rem == 7
		deferred := deferred_heap_c_alias_result(value, mut seen) or { panic(err) }
		assert deferred.quot == value
		assert deferred.rem == 7
	}
	assert seen == [i32(0), 42, -7]
}

type C.v_result_handle = uint

fn C.v_result_make_handle(value uint) C.v_result_handle

fn result_c_handle(value uint) !C.v_result_handle {
	handle := C.v_result_make_handle(value)
	return handle
}

fn option_c_handle(value uint) ?C.v_result_handle {
	handle := C.v_result_make_handle(value)
	return handle
}

fn deferred_result_c_handle(value uint, mut seen []uint) !C.v_result_handle {
	defer { seen << value }
	handle := C.v_result_make_handle(value)
	return handle
}

fn deferred_option_c_handle(value uint, mut seen []uint) ?C.v_result_handle {
	defer { seen << value }
	handle := C.v_result_make_handle(value)
	return handle
}

fn failing_c_handle() !C.v_result_handle {
	return error_with_code('expected handle failure', 37)
}

fn absent_c_handle() ?C.v_result_handle {
	return none
}

fn test_c_numeric_alias_result_preserves_success_value() {
	values := [uint(0), uint(1), uint(0x12345678), ~uint(0)]
	mut deferred_values := []uint{}
	for value in values {
		handle := result_c_handle(value) or { panic('successful C handle became an error: ${err}') }
		assert uint(handle) == value
		optional := option_c_handle(value) or { panic('successful C handle became none') }
		assert uint(optional) == value
		deferred := deferred_result_c_handle(value, mut deferred_values) or { panic(err) }
		assert uint(deferred) == value
		deferred_option := deferred_option_c_handle(value, mut deferred_values) or { panic('none') }
		assert uint(deferred_option) == value
	}
	assert deferred_values.len == 2 * values.len
	for i, value in values {
		assert deferred_values[2 * i] == value
		assert deferred_values[2 * i + 1] == value
	}
}

fn test_c_numeric_alias_result_preserves_failure() {
	if _ := failing_c_handle() {
		assert false, 'an error became a successful C handle'
	} else {
		assert err.msg() == 'expected handle failure'
		assert err.code() == 37
	}
	if _ := absent_c_handle() {
		assert false, 'none became a successful C handle'
	}
}

// A typed integer of at most 64 bits combined with a float alias gives the base
// float type, also for an alias of an alias. Outside a generic function a float
// alias on the left and an integer literal keep the alias, as before. Inside one,
// an integer and a float alias of any depth give the base float in either order,
// as a single alias already did. 128-bit integers keep their existing types.
// Each result is stored in an inferred local, so the checks see the type the
// compiler chose.
const C.SEEK_CUR i32

fn promo_bits(x f64) u64 {
	return math.f64_bits(x)
}

type PromoFloat64 = f64
type PromoRatio64 = PromoFloat64
type PromoFloat32 = f32
type PromoRatio32 = PromoFloat32
type PromoCount = int
type PromoCount2 = PromoCount

const promo_seven = i64(7)
const promo_half = PromoRatio64(0.5)
const promo_product = promo_seven * promo_half

struct PromoFields {
	half64 PromoRatio64
	half32 PromoRatio32
}

fn check_promoted[T, U](x T, half U, expected_type string) {
	sum := x + half
	reverse_sum := half + x
	difference := x - half
	reverse_difference := half - x
	product := x * half
	reverse_product := half * x
	quotient := x / half
	reverse_quotient := half / x
	assert typeof(sum).name == expected_type
	assert typeof(reverse_sum).name == expected_type
	assert typeof(difference).name == expected_type
	assert typeof(reverse_difference).name == expected_type
	assert typeof(product).name == expected_type
	assert typeof(reverse_product).name == expected_type
	assert typeof(quotient).name == expected_type
	assert typeof(reverse_quotient).name == expected_type
	assert f64(sum) == 7.5
	assert f64(reverse_sum) == 7.5
	assert f64(difference) == 6.5
	assert f64(reverse_difference) == -6.5
	assert f64(product) == 3.5
	assert f64(reverse_product) == 3.5
	assert f64(quotient) == 14.0
	// Compare in the promoted width, without depending on float formatting.
	if expected_type == 'f32' {
		assert math.f32_bits(f32(reverse_quotient)) == math.f32_bits(f32(0.5) / f32(7))
	} else {
		assert math.f64_bits(f64(reverse_quotient)) == math.f64_bits(0.5 / f64(7))
	}
}

fn test_generic_integer_and_float_alias() {
	check_promoted(7, PromoFloat64(0.5), 'f64')
	check_promoted(7, PromoRatio64(0.5), 'f64')
	check_promoted(7, PromoFloat32(0.5), 'f32')
	check_promoted(7, PromoRatio32(0.5), 'f32')
	check_promoted(PromoCount2(7), PromoRatio64(0.5), 'f64')
	check_promoted(PromoCount2(7), PromoRatio32(0.5), 'f32')
	check_promoted(i8(7), PromoRatio64(0.5), 'f64')
	check_promoted(u8(7), PromoRatio64(0.5), 'f64')
	check_promoted(i16(7), PromoRatio64(0.5), 'f64')
	check_promoted(u16(7), PromoRatio64(0.5), 'f64')
	check_promoted(i32(7), PromoRatio64(0.5), 'f64')
	check_promoted(u32(7), PromoRatio64(0.5), 'f64')
	check_promoted(i64(7), PromoRatio64(0.5), 'f64')
	check_promoted(u64(7), PromoRatio64(0.5), 'f64')
	check_promoted(uint(7), PromoRatio64(0.5), 'f64')
	check_promoted(i8(7), PromoRatio32(0.5), 'f32')
	check_promoted(u8(7), PromoRatio32(0.5), 'f32')
	check_promoted(i16(7), PromoRatio32(0.5), 'f32')
	check_promoted(u16(7), PromoRatio32(0.5), 'f32')
	check_promoted(i32(7), PromoRatio32(0.5), 'f32')
	check_promoted(u32(7), PromoRatio32(0.5), 'f32')
	check_promoted(i64(7), PromoRatio32(0.5), 'f32')
	check_promoted(u64(7), PromoRatio32(0.5), 'f32')
	check_promoted(uint(7), PromoRatio32(0.5), 'f32')
}

fn test_each_integer_width_with_alias_locals_fields_and_elements() {
	m := PromoFloat64(0.5)
	s := PromoFloat32(0.5)
	f := PromoFields{
		half64: 0.5
		half32: 0.5
	}
	e64 := [PromoRatio64(0.5)]
	e32 := [PromoRatio32(0.5)]
	// `int(7)` would count as an integer literal, which adopts the alias.
	seven := 7
	a1 := i8(7) * f.half64
	a2 := u8(7) * f.half64
	a3 := i16(7) * f.half64
	a4 := u16(7) * f.half64
	a5 := i32(7) * f.half64
	a6 := u32(7) * f.half64
	a7 := i64(7) * f.half64
	a8 := u64(7) * f.half64
	a9 := seven * f.half64
	a10 := uint(7) * f.half64
	assert typeof(a1).name == 'f64' && f64(a1) == 3.5
	assert typeof(a2).name == 'f64' && f64(a2) == 3.5
	assert typeof(a3).name == 'f64' && f64(a3) == 3.5
	assert typeof(a4).name == 'f64' && f64(a4) == 3.5
	assert typeof(a5).name == 'f64' && f64(a5) == 3.5
	assert typeof(a6).name == 'f64' && f64(a6) == 3.5
	assert typeof(a7).name == 'f64' && f64(a7) == 3.5
	assert typeof(a8).name == 'f64' && f64(a8) == 3.5
	assert typeof(a9).name == 'f64' && f64(a9) == 3.5
	assert typeof(a10).name == 'f64' && f64(a10) == 3.5
	b1 := i8(7) - e32[0]
	b2 := u8(7) - e32[0]
	b3 := i16(7) - e32[0]
	b4 := u16(7) - e32[0]
	b5 := i32(7) - e32[0]
	b6 := u32(7) - e32[0]
	b7 := i64(7) - e32[0]
	b8 := u64(7) - e32[0]
	b9 := seven - e32[0]
	b10 := uint(7) - e32[0]
	assert typeof(b1).name == 'f32' && f32(b1) == f32(6.5)
	assert typeof(b2).name == 'f32' && f32(b2) == f32(6.5)
	assert typeof(b3).name == 'f32' && f32(b3) == f32(6.5)
	assert typeof(b4).name == 'f32' && f32(b4) == f32(6.5)
	assert typeof(b5).name == 'f32' && f32(b5) == f32(6.5)
	assert typeof(b6).name == 'f32' && f32(b6) == f32(6.5)
	assert typeof(b7).name == 'f32' && f32(b7) == f32(6.5)
	assert typeof(b8).name == 'f32' && f32(b8) == f32(6.5)
	assert typeof(b9).name == 'f32' && f32(b9) == f32(6.5)
	assert typeof(b10).name == 'f32' && f32(b10) == f32(6.5)
	x := 7
	c := u16(7) + e64[0]
	d := i64(7) + f.half32
	g := x * m
	h := x + s
	assert typeof(c).name == 'f64' && c == 7.5
	assert typeof(d).name == 'f32' && d == f32(7.5)
	assert typeof(g).name == 'f64' && g == 3.5
	assert typeof(h).name == 'f32' && h == f32(7.5)
	// The result goes where an f64 is expected, as the base type does.
	assert promo_bits(x * f.half64) == math.f64_bits(3.5)
	assert promo_bits(x * e64[0] + x) == math.f64_bits(10.5)
}

fn test_integer_alias_and_constants() {
	count := PromoCount2(7)
	f := PromoFields{
		half64: 0.5
		half32: 0.5
	}
	a := count * f.half64
	b := count + f.half32
	assert typeof(a).name == 'f64' && a == 3.5
	assert typeof(b).name == 'f32' && b == f32(7.5)
	c := promo_seven * promo_half
	assert typeof(c).name == 'f64' && c == 3.5
	// A constant takes the base float type, as `const c = 7 * promo_half` does.
	assert typeof(promo_product).name == 'f64'
	assert f64(promo_product) == 3.5
}

fn (x PromoFloat64) scalar() f64 {
	return f64(x)
}

fn test_float_alias_on_the_left_and_literals_keep_their_types() {
	a := PromoFloat64(7)
	b := PromoFloat64(0.5)
	c := PromoRatio64(0.5)
	values := [a, b]
	f := PromoFields{
		half64: 0.5
		half32: 0.5
	}
	x := a + b
	y := a + c
	z := values[0] + values[1]
	r := f.half64 * 7
	s := f.half32 * 7
	t := 7 * f.half64
	u := 0.5 + f.half64
	assert typeof(x).name == 'PromoFloat64'
	assert typeof(y).name == 'PromoFloat64'
	assert typeof(z).name == 'PromoFloat64'
	assert typeof(r).name == 'PromoRatio64'
	assert typeof(s).name == 'PromoRatio32'
	assert typeof(t).name == 'PromoRatio64'
	assert typeof(u).name == 'f64'
	assert x.scalar() == 7.5
	assert y.scalar() == 7.5
	assert z.scalar() == 7.5
	assert f64(r) == 3.5
	assert f32(s) == f32(3.5)
	assert f64(t) == 3.5
	assert u == 1.0
}

fn promo_ratio64_bits(x PromoRatio64) u64 {
	return math.f64_bits(f64(x))
}

fn promo_ratio32_bits(x PromoRatio32) u32 {
	return math.f32_bits(f32(x))
}

fn test_promoted_expression_as_nested_float_alias_argument() {
	x := 7
	r64 := PromoRatio64(0.5)
	r32 := PromoRatio32(0.5)
	fields := PromoFields{
		half64: r64
		half32: r32
	}
	values := [r64]
	// These calls already compile on dev, where the argument is inferred as
	// int. Inferring the base float must preserve the nested alias parameter.
	assert promo_ratio64_bits(x + r64) == math.f64_bits(7.5)
	assert promo_ratio64_bits(x - r64) == math.f64_bits(6.5)
	assert promo_ratio64_bits(x * r64) == math.f64_bits(3.5)
	assert promo_ratio64_bits(x / r64) == math.f64_bits(14.0)
	assert promo_ratio32_bits(x + r32) == math.f32_bits(f32(7.5))
	assert promo_ratio32_bits(x - r32) == math.f32_bits(f32(6.5))
	assert promo_ratio32_bits(x * r32) == math.f32_bits(f32(3.5))
	assert promo_ratio32_bits(x / r32) == math.f32_bits(f32(14.0))
	assert promo_ratio64_bits(x * fields.half64) == math.f64_bits(3.5)
	assert promo_ratio64_bits(x * values[0]) == math.f64_bits(3.5)
	assert promo_bits(x * r64) == math.f64_bits(3.5)
	product := x * r64
	assert promo_ratio64_bits(product) == math.f64_bits(3.5)
}

fn check_wide_alias_keeps_integer[T, U](x T, factor U, expected_type string) {
	product := x * factor
	assert typeof(product).name == expected_type
	assert i128(product) == i128(14)
}

fn test_128_bit_alias_arithmetic_keeps_existing_types() {
	// Inferring a float here would leave a struct operand in a C float
	// operation on the portable 128-bit representation.
	signed := i128(7)
	unsigned := u128(7)
	factor32 := PromoRatio32(2)
	factor64 := PromoRatio64(2)
	a := signed * factor32
	b := unsigned * factor64
	assert typeof(a).name == 'i128' && a == i128(14)
	assert typeof(b).name == 'u128' && b == u128(14)
	check_wide_alias_keeps_integer(signed, factor32, 'i128')
	check_wide_alias_keeps_integer(signed, factor64, 'i128')
	check_wide_alias_keeps_integer(unsigned, factor32, 'u128')
	check_wide_alias_keeps_integer(unsigned, factor64, 'u128')
}

fn check_generic_c_selector[T](r T) {
	a := C.SEEK_CUR * r
	b := r * C.SEEK_CUR
	assert typeof(a).name == 'f64'
	assert typeof(b).name == 'f64'
	assert math.f64_bits(a) == math.f64_bits(0.5)
	assert math.f64_bits(b) == math.f64_bits(0.5)
}

fn check_generic_mod_not_promoted[T, U](i T, r U) int {
	x := i % r
	return x
}

fn test_generic_c_selector_and_mod_operator() {
	check_generic_c_selector(PromoRatio64(0.5))
	assert check_generic_mod_not_promoted(7, PromoRatio64(2.0)) == 1
}

// Last, because an integer result type turns this division into an integer
// division by zero, which stops the program.
fn test_division_by_an_alias_field_element_or_constant() {
	x := 7
	f := PromoFields{
		half64: 0.5
		half32: 0.5
	}
	values := [PromoRatio64(0.5)]
	a := x / f.half64
	b := f.half64 / x
	c := x / f.half32
	d := f.half32 / x
	e := x / values[0]
	g := promo_seven / promo_half
	assert typeof(a).name == 'f64'
	assert typeof(c).name == 'f32'
	assert typeof(e).name == 'f64'
	assert typeof(g).name == 'f64'
	// A float alias on the left keeps its own type.
	assert typeof(b).name == 'PromoRatio64'
	assert typeof(d).name == 'PromoRatio32'
	assert a == 14.0
	assert c == f32(14.0)
	assert e == 14.0
	assert g == 14.0
	assert math.f64_bits(f64(b)) == math.f64_bits(0.5 / f64(7))
	assert math.f32_bits(f32(d)) == math.f32_bits(f32(0.5) / f32(7))
}
