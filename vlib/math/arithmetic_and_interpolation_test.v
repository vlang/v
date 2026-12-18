import math

fn test_min() {
	assert math.min(42, 13) == 13
	assert math.min(5, -10) == -10
	assert math.min(7.1, 7.3) == 7.1
	assert math.min(u32(32), u32(17)) == 17
}

fn test_max() {
	assert math.max(42, 13) == 42
	assert math.max(5, -10) == 5
	assert math.max(7.1, 7.3) == 7.3
	assert math.max(u32(60), u32(17)) == 60
}

fn test_abs() {
	assert math.abs(99) == 99
	assert math.abs(-10) == 10
	assert math.abs(1.2345) == 1.2345
	assert math.abs(-5.5) == 5.5
}

fn test_max_min_int_has_type_of_int() {
	assert math.max(int(100), min_int) == 100
	assert math.min(int(100), max_int) == 100
}

// NaN must propagate regardless of which argument holds it. Go's `min`/`max`
// builtins do the same, so `min(NaN, 1)` and `min(1, NaN)` both return NaN.
fn test_min_max_nan() {
	assert math.is_nan(math.min(math.nan(), 1.0))
	assert math.is_nan(math.min(1.0, math.nan()))
	assert math.is_nan(math.max(math.nan(), 1.0))
	assert math.is_nan(math.max(1.0, math.nan()))
	assert math.is_nan(math.min(math.nan(), math.nan()))
	assert math.is_nan(math.max(math.nan(), math.nan()))
	nan32 := f32(math.nan())
	assert math.is_nan(math.min(nan32, f32(1)))
	assert math.is_nan(math.min(f32(1), nan32))
	assert math.is_nan(math.max(nan32, f32(1)))
	assert math.is_nan(math.max(f32(1), nan32))
	assert math.is_nan(math.min(nan32, nan32))
	assert math.is_nan(math.max(nan32, nan32))
}

type MinMaxFloat64 = f64

type MinMaxFloat32 = f32

fn test_min_max_float_alias_nan() {
	nan64 := MinMaxFloat64(math.nan())
	nan32 := MinMaxFloat32(math.nan())
	assert math.is_nan(f64(math.min(nan64, MinMaxFloat64(1))))
	assert math.is_nan(f64(math.min(MinMaxFloat64(1), nan64)))
	assert math.is_nan(f64(math.max(nan64, MinMaxFloat64(1))))
	assert math.is_nan(f64(math.max(MinMaxFloat64(1), nan64)))
	assert math.is_nan(f32(math.min(nan32, MinMaxFloat32(1))))
	assert math.is_nan(f32(math.min(MinMaxFloat32(1), nan32)))
	assert math.is_nan(f32(math.max(nan32, MinMaxFloat32(1))))
	assert math.is_nan(f32(math.max(MinMaxFloat32(1), nan32)))
}

// The non-float branch must keep returning a value of the argument type and
// must not change the result for types where NaN has no meaning.
fn test_min_max_abs_non_float_types() {
	assert math.min('a', 'b') == 'a'
	assert math.max('a', 'b') == 'b'
	assert math.abs(99) == 99
	assert math.abs(-10) == 10
}

// Equal non-NaN arguments retain the existing choice of the second argument.
fn test_min_max_preserve_signed_zero_tie_breaks() {
	nz := -0.0
	assert math.f64_bits(math.min(0.0, nz)) == math.f64_bits(nz)
	assert math.f64_bits(math.min(nz, 0.0)) == math.f64_bits(0.0)
	assert math.f64_bits(math.max(0.0, nz)) == math.f64_bits(nz)
	assert math.f64_bits(math.max(nz, 0.0)) == math.f64_bits(0.0)
	nz32 := f32(nz)
	assert math.f32_bits(math.min(f32(0), nz32)) == math.f32_bits(nz32)
	assert math.f32_bits(math.min(nz32, f32(0))) == math.f32_bits(f32(0))
	assert math.f32_bits(math.max(f32(0), nz32)) == math.f32_bits(nz32)
	assert math.f32_bits(math.max(nz32, f32(0))) == math.f32_bits(f32(0))
}

fn test_square() {
	assert math.square(0) == 0
	assert math.square(1) == 1
	assert math.square(-1) == 1
	assert math.square(5) == 25
	assert math.square(u8(3)) == 9
	assert math.square(u32(10)) == 100
	assert math.square(-7) == 49
}

fn test_cube() {
	assert math.cube(0) == 0
	assert math.cube(1) == 1
	assert math.cube(-1) == -1
	assert math.cube(5) == 125
	assert math.cube(u8(3)) == 27
	assert math.cube(u32(10)) == 1000
	assert math.cube(-7) == -343
}

fn test_modulo() {
	assert math.modulo_euclid(5, 1) == 0
	assert math.modulo_floored(5, 1) == 0
	assert math.modulo_truncated(5, 1) == 0
	assert math.modulo_euclid(5, 2) == 1
	assert math.modulo_floored(5, 2) == 1
	assert math.modulo_truncated(5, 2) == 1
	assert math.modulo_euclid(5, 3) == 2
	assert math.modulo_floored(5, 3) == 2
	assert math.modulo_truncated(5, 3) == 2
	assert math.modulo_euclid(5, 4) == 1
	assert math.modulo_floored(5, 4) == 1
	assert math.modulo_truncated(5, 4) == 1
	assert math.modulo_euclid(5, 5) == 0
	assert math.modulo_floored(5, 5) == 0
	assert math.modulo_truncated(5, 5) == 0
	assert math.modulo_euclid(-5, 1) == 0
	assert math.modulo_floored(-5, 1) == 0
	assert math.modulo_truncated(-5, 1) == 0
	assert math.modulo_euclid(-5, 2) == 1
	assert math.modulo_floored(-5, 2) == 1
	assert math.modulo_truncated(-5, 2) == -1
	assert math.modulo_euclid(-5, 3) == 1
	assert math.modulo_floored(-5, 3) == 1
	assert math.modulo_truncated(-5, 3) == -2
	assert math.modulo_euclid(-5, 4) == 3
	assert math.modulo_floored(-5, 4) == 3
	assert math.modulo_truncated(-5, 4) == -1
	assert math.modulo_euclid(-5, 5) == 0
	assert math.modulo_floored(-5, 5) == 0
	assert math.modulo_truncated(-5, 5) == 0
	assert math.modulo_euclid(1, 5) == 1
	assert math.modulo_floored(1, 5) == 1
	assert math.modulo_truncated(1, 5) == 1
	assert math.modulo_euclid(2, 5) == 2
	assert math.modulo_floored(2, 5) == 2
	assert math.modulo_truncated(2, 5) == 2
	assert math.modulo_euclid(3, 5) == 3
	assert math.modulo_floored(3, 5) == 3
	assert math.modulo_truncated(3, 5) == 3
	assert math.modulo_euclid(4, 5) == 4
	assert math.modulo_floored(4, 5) == 4
	assert math.modulo_truncated(4, 5) == 4
	assert math.modulo_euclid(-1, 5) == 4
	assert math.modulo_floored(-1, 5) == 4
	assert math.modulo_truncated(-1, 5) == -1
	assert math.modulo_euclid(-2, 5) == 3
	assert math.modulo_floored(-2, 5) == 3
	assert math.modulo_truncated(-2, 5) == -2
	assert math.modulo_euclid(-3, 5) == 2
	assert math.modulo_floored(-3, 5) == 2
	assert math.modulo_truncated(-3, 5) == -3
	assert math.modulo_euclid(-4, 5) == 1
	assert math.modulo_floored(-4, 5) == 1
	assert math.modulo_truncated(-4, 5) == -4
	assert math.modulo_euclid(-1, -5) == 4
	assert math.modulo_floored(-1, -5) == -1
	assert math.modulo_truncated(-1, -5) == -1
	assert math.modulo_euclid(-2, -5) == 3
	assert math.modulo_floored(-2, -5) == -2
	assert math.modulo_truncated(-2, -5) == -2
	assert math.modulo_euclid(-3, -5) == 2
	assert math.modulo_floored(-3, -5) == -3
	assert math.modulo_truncated(-3, -5) == -3
	assert math.modulo_euclid(-4, -5) == 1
	assert math.modulo_floored(-4, -5) == -4
	assert math.modulo_truncated(-4, -5) == -4
}

fn test_divide_both_positive() {
	assert math.divide_euclid(10, 2) == math.DivResult[int]{5, 0}
	assert math.divide_floored(10, 2) == math.DivResult[int]{5, 0}
	assert math.divide_truncated(10, 2) == math.DivResult[int]{5, 0}

	assert math.divide_euclid(10, 3) == math.DivResult[int]{3, 1}
	assert math.divide_floored(10, 3) == math.DivResult[int]{3, 1}
	assert math.divide_truncated(10, 3) == math.DivResult[int]{3, 1}

	assert math.divide_euclid(10, 5) == math.DivResult[int]{2, 0}
	assert math.divide_floored(10, 5) == math.DivResult[int]{2, 0}
	assert math.divide_truncated(10, 5) == math.DivResult[int]{2, 0}

	assert math.divide_euclid(10, 7) == math.DivResult[int]{1, 3}
	assert math.divide_floored(10, 7) == math.DivResult[int]{1, 3}
	assert math.divide_truncated(10, 7) == math.DivResult[int]{1, 3}
}

fn test_divide_positive_divident_and_negative_divisor() {
	assert math.divide_euclid(10, -2) == math.DivResult[int]{-5, 0}
	assert math.divide_floored(10, -2) == math.DivResult[int]{-5, 0}
	assert math.divide_truncated(10, -2) == math.DivResult[int]{-5, 0}

	assert math.divide_euclid(10, -3) == math.DivResult[int]{-3, 1}
	assert math.divide_floored(10, -3) == math.DivResult[int]{-4, -2}
	assert math.divide_truncated(10, -3) == math.DivResult[int]{-3, 1}

	assert math.divide_euclid(10, -5) == math.DivResult[int]{-2, 0}
	assert math.divide_floored(10, -5) == math.DivResult[int]{-2, 0}
	assert math.divide_truncated(10, -5) == math.DivResult[int]{-2, 0}

	assert math.divide_euclid(10, -7) == math.DivResult[int]{-1, 3}
	assert math.divide_floored(10, -7) == math.DivResult[int]{-2, -4}
	assert math.divide_truncated(10, -7) == math.DivResult[int]{-1, 3}
}

fn test_divide_negative_divident_and_positive_divisor() {
	assert math.divide_euclid(-10, 2) == math.DivResult[int]{-5, 0}
	assert math.divide_floored(-10, 2) == math.DivResult[int]{-5, 0}
	assert math.divide_truncated(-10, 2) == math.DivResult[int]{-5, 0}

	assert math.divide_euclid(-10, 3) == math.DivResult[int]{-4, 2}
	assert math.divide_floored(-10, 3) == math.DivResult[int]{-4, 2}
	assert math.divide_truncated(-10, 3) == math.DivResult[int]{-3, -1}

	assert math.divide_euclid(-10, 5) == math.DivResult[int]{-2, 0}
	assert math.divide_floored(-10, 5) == math.DivResult[int]{-2, 0}
	assert math.divide_truncated(-10, 5) == math.DivResult[int]{-2, 0}

	assert math.divide_euclid(-10, 7) == math.DivResult[int]{-2, 4}
	assert math.divide_floored(-10, 7) == math.DivResult[int]{-2, 4}
	assert math.divide_truncated(-10, 7) == math.DivResult[int]{-1, -3}
}

fn test_divide_both_negative() {
	assert math.divide_euclid(-10, -2) == math.DivResult[int]{5, 0}
	assert math.divide_floored(-10, -2) == math.DivResult[int]{5, 0}
	assert math.divide_truncated(-10, -2) == math.DivResult[int]{5, 0}

	assert math.divide_euclid(-10, -3) == math.DivResult[int]{4, 2}
	assert math.divide_floored(-10, -3) == math.DivResult[int]{3, -1}
	assert math.divide_truncated(-10, -3) == math.DivResult[int]{3, -1}

	assert math.divide_euclid(-10, -5) == math.DivResult[int]{2, 0}
	assert math.divide_floored(-10, -5) == math.DivResult[int]{2, 0}
	assert math.divide_truncated(-10, -5) == math.DivResult[int]{2, 0}

	assert math.divide_euclid(-10, -7) == math.DivResult[int]{2, 4}
	assert math.divide_floored(-10, -7) == math.DivResult[int]{1, -3}
	assert math.divide_truncated(-10, -7) == math.DivResult[int]{1, -3}
}

const floored_dividends = [-10, -7, -5, -1, 0, 1, 5, 7, 10]!
const floored_divisors = [-7, -3, -1, 1, 3, 7]!

fn test_floored_division_invariants_issue_31082() {
	// The issue asks for a floored `div`/`mod` pair with:
	// (a div b) * b + (a mod b) == a, (a div b) * b <= a,
	// and `mod` taking the sign of the divisor.
	assert math.divide_floored(-10, 7) == math.DivResult[int]{-2, 4}
	assert math.modulo_floored(-10, 7) == 4
	assert -10 % 7 == -3
	for a in floored_dividends {
		for b in floored_divisors {
			d := math.divide_floored(a, b)
			assert d.quot * b + d.rem == a
			if b > 0 {
				assert d.quot * b <= a
			} else {
				assert d.quot * b >= a
			}
			assert d.rem == math.modulo_floored(a, b)
			if b > 0 {
				assert d.rem >= 0 && d.rem < b
			} else {
				assert d.rem <= 0 && d.rem > b
			}
		}
	}
	// Same invariants hold for wider integer types.
	assert math.divide_floored(i64(-10), i64(7)) == math.DivResult[i64]{-2, 4}
	assert math.modulo_floored(i64(-10), i64(7)) == 4
}

fn test_wrapping_u8() {
	assert (math.wrapping[u8](200) + math.wrapping[u8](100)).value == 44
	assert (math.wrapping[u8](255) + math.wrapping[u8](1)).value == 0
	assert (math.wrapping[u8](0) - math.wrapping[u8](1)).value == 255
	assert (math.wrapping[u8](16) * math.wrapping[u8](16)).value == 0
	assert (math.wrapping[u8](200) % math.wrapping[u8](7)).value == 4
	assert math.wrapping[u8](1).neg().value == 255
}

fn test_wrapping_i8() {
	assert (math.wrapping[i8](100) + math.wrapping[i8](100)).value == -56
	assert (math.wrapping[i8](127) + math.wrapping[i8](1)).value == -128
	assert (math.wrapping[i8](-128) - math.wrapping[i8](1)).value == 127
	assert (math.wrapping[i8](-128) / math.wrapping[i8](-1)).value == -128
	assert math.wrapping[i8](-128).neg().value == -128
	assert (math.wrapping[i8](-128) % math.wrapping[i8](-1)).value == 0
}

fn test_wrapping_u64_i64() {
	max_u64 := math.maxof[u64]()
	min_i64 := math.minof[i64]()
	max_i64 := math.maxof[i64]()
	assert (math.wrapping[u64](max_u64) + math.wrapping[u64](1)).value == 0
	assert (math.wrapping[u64](max_u64) * math.wrapping[u64](2)).value == max_u64 - 1
	assert (math.wrapping[i64](min_i64) - math.wrapping[i64](1)).value == max_i64
	assert (math.wrapping[i64](min_i64) / math.wrapping[i64](-1)).value == min_i64
	assert (math.wrapping[i64](max_i64) + math.wrapping[i64](1)).value == min_i64
}

fn test_wrapping_other_widths() {
	assert (math.wrapping[u32](4000000000) + math.wrapping[u32](4000000000)).value == 3705032704
	assert (math.wrapping[i16](20000) + math.wrapping[i16](20000)).value == -25536
	assert (math.wrapping[u16](60000) * math.wrapping[u16](2)).value == 54464
	assert (math.wrapping[i32](-2147483648) - math.wrapping[i32](1)).value == 2147483647
}

fn test_wrapping_helpers() {
	assert math.wrapping(3) == math.wrapping(1) + math.wrapping(2)
	assert math.wrapping[u8](44).str() == '44'
	assert math.saturating(7).value == 7
}

fn test_saturating_u8() {
	assert (math.saturating[u8](200) + math.saturating[u8](100)).value == 255
	assert (math.saturating[u8](255) + math.saturating[u8](1)).value == 255
	assert (math.saturating[u8](5) - math.saturating[u8](10)).value == 0
	assert (math.saturating[u8](16) * math.saturating[u8](16)).value == 255
	assert (math.saturating[u8](7) / math.saturating[u8](2)).value == 3
	assert math.saturating[u8](5).neg().value == 0
	assert math.saturating[u8](0).neg().value == 0
}

fn test_saturating_i8() {
	assert (math.saturating[i8](100) + math.saturating[i8](100)).value == 127
	assert (math.saturating[i8](-100) + math.saturating[i8](-100)).value == -128
	assert (math.saturating[i8](-120) - math.saturating[i8](20)).value == -128
	assert (math.saturating[i8](-128) / math.saturating[i8](-1)).value == 127
	assert math.saturating[i8](-128).neg().value == 127
	assert math.saturating[i8](5).neg().value == -5
	assert (math.saturating[i8](5) - math.saturating[i8](10)).value == -5
}

fn test_saturating_u64_i64() {
	max_u64 := math.maxof[u64]()
	min_i64 := math.minof[i64]()
	max_i64 := math.maxof[i64]()
	assert (math.saturating[u64](max_u64) + math.saturating[u64](1)).value == max_u64
	assert (math.saturating[u64](max_u64) * math.saturating[u64](2)).value == max_u64
	assert (math.saturating[u64](0) - math.saturating[u64](1)).value == 0
	assert (math.saturating[i64](min_i64) - math.saturating[i64](1)).value == min_i64
	assert (math.saturating[i64](max_i64) + math.saturating[i64](1)).value == max_i64
	assert (math.saturating[i64](min_i64) / math.saturating[i64](-1)).value == max_i64
	assert (math.saturating[i64](min_i64) * math.saturating[i64](min_i64)).value == max_i64
	assert (math.saturating[i64](min_i64) * math.saturating[i64](0)).value == 0
}

fn test_saturating_other_widths() {
	assert (math.saturating[u16](60000) + math.saturating[u16](60000)).value == 65535
	assert (math.saturating[u16](100) - math.saturating[u16](200)).value == 0
	assert (math.saturating[i32](2000000000) * math.saturating[i32](2)).value == 2147483647
	assert (math.saturating[i32](-2147483648) / math.saturating[i32](-1)).value == 2147483647
	assert math.saturating[i32](-3).str() == '-3'
}

fn test_minimum_remainder_negative_one() {
	min_i64 := math.minof[i64]()
	assert (math.wrapping[i64](min_i64) % math.wrapping[i64](-1)).value == 0
	assert (math.saturating[i64](min_i64) % math.saturating[i64](-1)).value == 0
	assert (math.wrapping[i32](math.minof[i32]()) % math.wrapping[i32](-1)).value == 0
	assert (math.saturating[i32](math.minof[i32]()) % math.saturating[i32](-1)).value == 0
	assert (math.saturating[i8](-128) % math.saturating[i8](-1)).value == 0
}

const decay = 100

fn test_mix() {
	assert math.mix(0.0, 100.0, 0.0) == 0.0
	assert math.mix(0.0, 100.0, 0.1) == 10.0
	assert math.mix(0.0, 100.0, 0.2) == 20.0
	assert math.mix(0.0, 100.0, 0.5) == 50.0
	assert math.mix(0.0, 100.0, 0.8) == 80.0
	assert math.mix(0.0, 100.0, 0.9) == 90.0
	assert math.mix(0.0, 100.0, 1.0) == 100.0

	assert math.mix(100.0, 500.0, 0.0) == 100.0
	assert math.mix(100.0, 500.0, 0.1) == 140.0
	assert math.mix(100.0, 500.0, 0.2) == 180.0
	assert math.mix(100.0, 500.0, 0.5) == 300.0
	assert math.mix(100.0, 500.0, 0.8) == 420.0
	assert math.mix(100.0, 500.0, 0.9) == 460.0
	assert math.mix(100.0, 500.0, 1.0) == 500.0
}

fn test_exp_decay() {
	assert math.exp_decay(0.0, 100.0, decay, 0.0) == 0.0
	assert math.exp_decay(0.0, 100.0, decay, 1.0) == 100.0

	assert math.exp_decay(100.0, 500.0, decay, 0.0) == 100.0
	assert math.exp_decay(100.0, 500.0, decay, 1.0) == 500.0

	assert math.exp_decay(0, 100, decay, 0.0) == 0
	assert math.exp_decay(0, 100, decay, 1.0) == 100

	assert math.exp_decay(100, 500, decay, 0.0) == 100
	assert math.exp_decay(100, 500, decay, 1.0) == 500
}

fn test_clip() {
	assert math.clip(0.0, 10.0, 50.0) == 10.0
	assert math.clip(5.5, 10.0, 50.0) == 10.0
	assert math.clip(10.0, 10.0, 50.0) == 10.0
	assert math.clip(20.0, 10.0, 50.0) == 20.0
	assert math.clip(50.0, 10.0, 50.0) == 50.0
	assert math.clip(80.0, 10.0, 50.0) == 50.0
	assert math.clip(90.5, 10.0, 50.0) == 50.0

	assert math.clip(0, 10, 50) == 10
	assert math.clip(5, 10, 50) == 10
	assert math.clip(10, 10, 50) == 10
	assert math.clip(20, 10, 50) == 20
	assert math.clip(50, 10, 50) == 50
	assert math.clip(80, 10, 50) == 50
	assert math.clip(90, 10, 50) == 50
}

// The test curve control points are taken from: https://cubic-bezier.com/#.19,-0.09,.42,1.19
const curve = [
	math.BezierPoint{0, 0},
	math.BezierPoint{0.19, -0.09},
	math.BezierPoint{0.42, 1.19},
	math.BezierPoint{1.0, 1.0},
]
const bezier_x = curve.map(it.x)
const bezier_y = curve.map(it.y)
const bx_fa = [4]f64{init: curve[index].x}
const by_fa = [4]f64{init: curve[index].y}

fn test_cubic_bezier() {
	assert math.cubic_bezier(0.0, curve) == math.BezierPoint{curve[0].x, curve[0].x}
	assert math.cubic_bezier(0.5, curve) == math.BezierPoint{0.35375, 0.5375}
	assert math.cubic_bezier(1.0, curve) == math.BezierPoint{curve[3].x, curve[3].x}
}

fn test_cubic_bezier_a() {
	assert math.cubic_bezier_a(0.0, bezier_x, bezier_y) == math.BezierPoint{bezier_x[0], bezier_y[0]}
	assert math.cubic_bezier_a(0.5, bezier_x, bezier_y) == math.BezierPoint{0.35375, 0.5375}
	assert math.cubic_bezier_a(1.0, bezier_x, bezier_y) == math.BezierPoint{bezier_x[3], bezier_y[3]}
}

fn test_cubic_bezier_fa() {
	assert math.cubic_bezier_fa(0.0, bx_fa, by_fa) == math.BezierPoint{bx_fa[0], by_fa[0]}
	assert math.cubic_bezier_fa(0.5, bx_fa, by_fa) == math.BezierPoint{0.35375, 0.5375}
	assert math.cubic_bezier_fa(1.0, bx_fa, by_fa) == math.BezierPoint{bx_fa[3], by_fa[3]}
}

fn test_remap() {
	assert math.remap(20, 1, 100, 50, 5000) == 1000
	assert math.remap(20.0, 1, 100, 50, 5000) == 1000.0

	assert math.remap(55, 1, 100, 52, 5000) == 2750
	assert math.remap(55.0, 1, 100, 52, 5000) == 2750.909090909091

	assert math.remap(25, 1, 100, 50, 5000) == 1250
	assert math.remap(25, 1, 100, -50, -5000) == -1250
	assert math.remap(25, 1, 100, 5000, 50) == 3800
	assert math.remap(25, 1, 100, -5000, -50) == -3800
	assert math.remap(25, 100, 1, 50, 5000) == 3800
	assert math.remap(25, 100, 1, -50, -5000) == -3800
	assert math.remap(25, 100, 1, 5000, 50) == 1250
	assert math.remap(25, 100, 1, -5000, -50) == -1250
}

fn test_smoothstep() {
	assert math.smoothstep(0.0, 1, 0) == 0
	assert math.close(math.smoothstep(0.0, 1, 0.05), 0.00725)
	assert math.close(math.smoothstep(0.0, 1, 0.1), 0.028)
	assert math.smoothstep(0.0, 1, 0.5) == 0.5
	assert math.close(math.smoothstep(0.0, 1, 0.9), 0.972)
	assert math.close(math.smoothstep(0.0, 1, 0.95), 0.99275)
	assert math.smoothstep(0.0, 1, 1) == 1
}

fn test_smootherstep() {
	assert math.smootherstep(0.0, 1, 0) == 0
	assert math.close(math.smootherstep(0.0, 1, 0.05), 0.001158125)
	assert math.close(math.smootherstep(0.0, 1, 0.1), 0.00856)
	assert math.smootherstep(0.0, 1, 0.5) == 0.5
	assert math.close(math.smootherstep(0.0, 1, 0.9), 0.99144)
	assert math.close(math.smootherstep(0.0, 1, 0.95), 0.998841875)
	assert math.smootherstep(0.0, 1, 1) == 1
	assert math.close(math.smootherstep(0.0, 1, 0.12345), 0.01550187121622219)
	assert math.close(math.smootherstep(0.0, 1, 12345.12345), 1.0)
}

fn test_minmax_orders_the_pair_ascending() {
	mut lo, mut hi := math.minmax(3.0, 7.0)
	assert lo == 3.0
	assert hi == 7.0

	lo, hi = math.minmax(7.0, 3.0)
	assert lo == 3.0
	assert hi == 7.0

	lo, hi = math.minmax(-4.0, -1.5)
	assert lo == -4.0
	assert hi == -1.5

	lo, hi = math.minmax(5.0, 5.0)
	assert lo == 5.0
	assert hi == 5.0

	lo, hi = math.minmax(0.0, -0.0)
	assert lo == 0.0
	assert hi == 0.0
}

fn test_cubic_bezier_coords_endpoints() {
	// documented: t == 0.0 yields (x0,y0) and t == 1.0 yields (x3,y3)
	x0, x1, x2, x3 := f64(0.0), 0.25, 0.75, 1.0
	y0, y1, y2, y3 := f64(0.0), 2.0, 8.0, 9.0
	start := math.cubic_bezier_coords(0.0, x0, x1, x2, x3, y0, y1, y2, y3)
	assert start.x == x0
	assert start.y == y0
	finish := math.cubic_bezier_coords(1.0, x0, x1, x2, x3, y0, y1, y2, y3)
	assert finish.x == x3
	assert finish.y == y3
}

const bezier_bounds_parameters = [f64(0.0), 0.1, 0.25, 0.5, 0.75, 0.9, 1.0]!

fn test_cubic_bezier_coords_halfway_is_symmetric() {
	// with the control points mirrored around the midpoint, t == 0.5 lands there
	mid := math.cubic_bezier_coords(0.5, 0.0, 0.0, 1.0, 1.0, 0.0, 0.0, 1.0, 1.0)
	assert mid.x == 0.5
	assert mid.y == 0.5
	// the Bernstein weights sum to 1 for every t, so the result stays inside the hull
	for t in bezier_bounds_parameters {
		p := math.cubic_bezier_coords(t, 0.0, 0.25, 0.75, 1.0, 0.0, 2.0, 8.0, 9.0)
		assert p.x >= 0.0 && p.x <= 1.0
		assert p.y >= 0.0 && p.y <= 9.0
	}
}

const bezier_axis_parameters = [f64(0.0), 0.3, 0.6, 1.0]!

fn test_cubic_bezier_coords_independent_axes() {
	xc := [f64(0.0), 0.25, 0.75, 1.0]!
	yc := [f64(0.0), 2.0, 8.0, 9.0]!
	for t in bezier_axis_parameters {
		p := math.cubic_bezier_coords(t, xc[0], xc[1], xc[2], xc[3], yc[0], yc[1], yc[2], yc[3])
		// changing only x coordinates leaves y unchanged
		q := math.cubic_bezier_coords(t, 1.0, 0.25, 0.75, 1.5, yc[0], yc[1], yc[2], yc[3])
		assert p.y == q.y
		// changing only y coordinates leaves x unchanged
		r := math.cubic_bezier_coords(t, xc[0], xc[1], xc[2], xc[3], 5.0, 2.0, 8.0, 9.0)
		assert p.x == r.x
	}
	// at t == 0.5 all three x coordinate sets give different points
	half := math.cubic_bezier_coords(0.5, xc[0], xc[1], xc[2], xc[3], yc[0], yc[1], yc[2], yc[3])
	other := math.cubic_bezier_coords(0.5, 1.0, 0.25, 0.75, 1.5, yc[0], yc[1], yc[2], yc[3])
	assert half.y == other.y
	assert half.x != other.x
}

const f32_samples = [f32(1.0), f32(-2.5), f32(0.0), f32(-0.0), f32(math.inf(1)), f32(math.inf(-1)),
	f32(3.14159), f32(1e-30), f32(1e30)]!

const f64_samples = [f64(1.0), f64(-2.5), f64(0.0), f64(-0.0), f64(math.inf(1)), f64(math.inf(-1)),
	f64(3.14159), f64(1e-300), f64(1e300)]!

fn test_f32_bits_known_patterns() {
	assert math.f32_bits(f32(1.0)) == u32(0x3f800000)
	assert math.f32_bits(f32(-2.5)) == u32(0xc0200000)
	assert math.f32_bits(f32(0.0)) == u32(0x00000000)
	assert math.f32_bits(f32(-0.0)) == u32(0x80000000)
	assert math.f32_bits(f32(math.inf(1))) == u32(0x7f800000)
	assert math.f32_bits(f32(math.inf(-1))) == u32(0xff800000)
}

fn test_f32_from_bits_known_patterns() {
	assert math.f32_from_bits(u32(0x3f800000)) == f32(1.0)
	assert math.f32_from_bits(u32(0xc0200000)) == f32(-2.5)
	assert math.f32_from_bits(u32(0x00000000)) == f32(0.0)
	assert math.f32_from_bits(u32(0x7f800000)) == math.inf(1)
	assert math.f32_from_bits(u32(0xff800000)) == math.inf(-1)
}

fn test_f32_bits_round_trip() {
	for x in f32_samples {
		assert math.f32_from_bits(math.f32_bits(x)) == x
		assert math.f32_bits(math.f32_from_bits(math.f32_bits(x))) == math.f32_bits(x)
	}
}

// NaN has many bit patterns, so f32_from_bits(f32_bits(nan)) is checked on the
// pattern rather than by ==, which is false for NaN.
fn test_f32_nan_pattern_round_trip() {
	nan_pattern := math.f32_bits(f32(math.nan()))
	nan_value := math.f32_from_bits(nan_pattern)
	assert u32(nan_pattern) & u32(0x7f800000) == u32(0x7f800000)
	assert u32(nan_pattern) & u32(0x007fffff) != 0
	assert nan_value != nan_value
	assert math.f32_bits(nan_value) == nan_pattern
}

fn test_f64_bits_known_patterns() {
	assert math.f64_bits(1.0) == u64(0x3ff0000000000000)
	assert math.f64_bits(-2.5) == u64(0xc004000000000000)
	assert math.f64_bits(0.0) == u64(0x0000000000000000)
	assert math.f64_bits(math.inf(1)) == u64(0x7ff0000000000000)
	assert math.f64_bits(math.inf(-1)) == u64(0xfff0000000000000)
	assert math.f64_bits(math.nan()) == u64(0x7ff8000000000001)
}

fn test_f64_from_bits_known_patterns() {
	assert math.f64_from_bits(u64(0x3ff0000000000000)) == 1.0
	assert math.f64_from_bits(u64(0xc004000000000000)) == -2.5
	assert math.f64_from_bits(u64(0x7ff0000000000000)) == math.inf(1)
	assert math.f64_from_bits(u64(0xfff0000000000000)) == math.inf(-1)
}

fn test_f64_bits_round_trip() {
	for x in f64_samples {
		assert math.f64_from_bits(math.f64_bits(x)) == x
		assert math.f64_bits(math.f64_from_bits(math.f64_bits(x))) == math.f64_bits(x)
	}
}

fn test_f64_nan_pattern_round_trip() {
	nan_pattern := math.f64_bits(math.nan())
	nan_value := math.f64_from_bits(nan_pattern)
	assert nan_pattern & u64(0x7ff0000000000000) == u64(0x7ff0000000000000)
	assert nan_pattern & u64(0x000fffffffffffff) != 0
	assert nan_value != nan_value
	assert math.f64_bits(nan_value) == nan_pattern
}

fn test_get_high_word() {
	assert math.get_high_word(1.0) == u32(0x3ff00000)
	assert math.get_high_word(-1.0) == u32(0xbff00000)
	assert math.get_high_word(0.0) == u32(0x00000000)
	assert math.get_high_word(math.inf(1)) == u32(0x7ff00000)
	assert math.get_high_word(2.0) == u32(0x40000000)
	for x in f64_samples {
		assert math.get_high_word(x) == u32(math.f64_bits(x) >> 32)
	}
}

fn test_with_set_low_word() {
	assert math.f64_bits(math.with_set_low_word(1.0, 0)) == u64(0x3ff0000000000000)
	assert math.f64_bits(math.with_set_low_word(1.0, 0xffffffff)) == u64(0x3ff00000ffffffff)
	assert math.with_set_low_word(1.0, 0) == 1.0
	// only the low 32 bits are replaced
	for x in f64_samples {
		assert math.get_high_word(math.with_set_low_word(x, 0)) == math.get_high_word(x)
		assert math.with_set_low_word(x, u32(math.f64_bits(x))) == x
	}
}

fn test_with_set_high_word() {
	assert math.with_set_high_word(0.0, u32(0x3ff00000)) == 1.0
	assert math.with_set_high_word(0.0, u32(0x40000000)) == 2.0
	assert math.with_set_high_word(1.0, u32(0x80000000)) == -0.0
	assert math.f64_bits(math.with_set_high_word(1.0, u32(0x80000000))) == u64(0x8000000000000000)
	// only the high 32 bits are replaced; the low word survives untouched
	for x in f64_samples {
		hi := math.get_high_word(x)
		assert math.with_set_high_word(x, hi) == x
		assert u32(math.f64_bits(math.with_set_high_word(x, u32(0x7ff00000)))) == u32(math.f64_bits(x))
	}
}

fn test_round_to_even() {
	assert math.round_to_even(0.123) == 0.0
	assert math.round_to_even(123.12345) == 123.00
}

fn test_rount_to_even_edge() {
	vrounds_ := [f64(-0.0), 0.0, -0.5, 0.5, -1.0, 1.0, 0.12345, 1.2345, 12.345, 123.45, 1234.5,
		12345.0, -math.pi, math.pi, math.inf(-1), math.inf(1), math.nan()]!
	rounds_ := [f64(0.0), 0.0, -0.0, 0.0, -1.0, 1.0, 0.0, 1.0, 12.0, 123.0, 1234.0, 12345, -3.0,
		3.0, math.inf(-1), math.inf(1), math.nan()]!
	for i, v in vrounds_ {
		assert math.alike(math.round_to_even(v), rounds_[i])
	}
}

fn test_log_base() {
	assert math.log(math.e) == 1.0
}

fn test_log2_base() {
	assert math.log2(2.0) == 1.0
}

fn test_log2_exact_powers_of_two() {
	for exponent in -1074 .. 1024 {
		x := math.ldexp(1.0, exponent)
		assert math.log2(x) == f64(exponent), 'exponent: ${exponent}'
	}
}

fn test_log2_special_values() {
	assert math.log2(0.0) == math.inf(-1)
	assert math.log2(-0.0) == math.inf(-1)
	assert math.log2(math.inf(1)) == math.inf(1)
	assert math.is_nan(math.log2(-1.0))
	assert math.is_nan(math.log2(math.inf(-1)))
	assert math.is_nan(math.log2(math.nan()))
	assert math.abs(math.log2(3.0) - 1.584962500721156) < 1e-15
}

fn test_log10_base() {
	assert math.log10(10.0) == 1.0
	assert math.log10(0.00000000000000001) == -17.0
}

fn test_log1p_base() {
	assert math.log1p(math.e - 1) == 1.0
}

fn test_log1p_inf() {
	assert math.log1p(math.inf(1)) == math.inf(1)
	assert math.log1p(-1.0) == math.inf(-1)
	assert math.is_nan(math.log1p(math.inf(-1)))
}

fn test_log_b_base() {
	assert math.log_b(2.0) == 1.0
}

const log_arguments = [f64(0.25), 0.5, 2.0, math.e, 7.25, 1000.0]!
const log_quotient_bases = [f64(2.0), 10.0, math.e]!

fn test_log_n_matches_log_quotient() {
	for x in log_arguments {
		for b in log_quotient_bases {
			assert math.abs(math.log_n(x, b) - math.log(x) / math.log(b)) < 1e-13
		}
	}
}

const log_identity_bases = [f64(2.0), 10.0, 0.5, math.e]!

fn test_log_n_same_base_is_one() {
	for b in log_identity_bases {
		assert math.log_n(b, b) == 1.0
	}
}

fn test_log_n_exact_powers() {
	assert math.log_n(8.0, 2.0) == 3.0
	assert math.log_n(100.0, 10.0) == 2.0
	assert math.log_n(1.0, 7.0) == 0.0
	// log_n(27, 3) is 3 up to the last ulp
	assert math.abs(math.log_n(27.0, 3.0) - 3.0) < 1e-15
}

const binary_exponents = [i32(0), 1, 2, 5, 10, 40]!

fn test_ilog_b_is_the_binary_exponent() {
	assert math.ilog_b(1.0) == 0
	assert math.ilog_b(1.5) == 0
	assert math.ilog_b(2.0) == 1
	assert math.ilog_b(3.9) == 1
	assert math.ilog_b(7.999) == 2
	assert math.ilog_b(8.0) == 3
	assert math.ilog_b(255.0) == 7
	assert math.ilog_b(256.0) == 8
	assert math.ilog_b(257.0) == 8
	for k in binary_exponents {
		assert math.ilog_b(math.pow(2.0, f64(k))) == k
	}
}

fn test_ilog_b_documented_special_cases() {
	assert math.ilog_b(1.0) == 0
	assert math.ilog_b(2.0) == 1
	assert math.ilog_b(0.5) == -1
	assert math.ilog_b(0.0) == int(min_i32)
	assert math.ilog_b(math.nan()) == int(max_i32)
	assert math.ilog_b(math.inf(1)) == int(max_i32)
	assert math.ilog_b(math.inf(-1)) == int(max_i32)
}

const cot_angles = [f64(0.1), 0.3, 0.7, 1.2, -0.4]!

fn test_cot_is_reciprocal_of_tan() {
	for x in cot_angles {
		assert math.cot(x) == 1.0 / math.tan(x)
	}
}

fn test_cot_exact_values() {
	assert math.abs(math.cot(math.pi / 4) - 1.0) < 1e-14
	assert math.cot(0.0) == math.inf(1)
}

fn test_logf() {
	assert math.logf(f32(1.0)) == f32(0.0)
	assert math.abs(math.logf(f32(math.e)) - f32(1.0)) < f32(1e-7)
	assert math.abs(math.logf(f32(10.0)) - f32(2.302585)) < f32(1e-6)
}

const logf_input_bits = [u32(1), 0x00800000, 0x7f7fffff]!

fn test_logf_special_values() {
	assert math.logf(f32(0.0)) == f32(math.inf(-1))
	assert math.logf(f32(-0.0)) == f32(math.inf(-1))
	assert math.logf(f32(math.inf(1))) == f32(math.inf(1))
	assert math.is_nan(math.logf(f32(-1.0)))
	assert math.is_nan(math.logf(f32(math.inf(-1))))
	assert math.is_nan(math.logf(f32(math.nan())))
	for bits in logf_input_bits {
		x := math.f32_from_bits(bits)
		assert math.abs(math.logf(x) - f32(math.log(f64(x)))) < f32(1e-5)
	}
}

fn test_acosh() {
	assert math.close(math.acosh(1234567890.12345), 21.627134039822003)
	assert math.close(math.acosh(12.123456789), 3.1865840454481904)
}

fn test_asinh() {
	assert math.close(math.asinh(1234567890.12345), 21.627134039822003)
	assert math.close(math.asinh(12.123456789), 3.1899859431901603)
}
