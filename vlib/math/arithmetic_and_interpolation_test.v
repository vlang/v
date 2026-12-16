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

fn test_floored_division_invariants_issue_31082() {
	// The issue asks for a floored `div`/`mod` pair with:
	// (a div b) * b + (a mod b) == a, (a div b) * b <= a,
	// and `mod` taking the sign of the divisor.
	assert math.divide_floored(-10, 7) == math.DivResult[int]{-2, 4}
	assert math.modulo_floored(-10, 7) == 4
	assert -10 % 7 == -3
	for a in [-10, -7, -5, -1, 0, 1, 5, 7, 10]! {
		for b in [-7, -3, -1, 1, 3, 7]! {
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

fn test_cubic_bezier_coords_halfway_is_symmetric() {
	// with the control points mirrored around the midpoint, t == 0.5 lands there
	mid := math.cubic_bezier_coords(0.5, 0.0, 0.0, 1.0, 1.0, 0.0, 0.0, 1.0, 1.0)
	assert mid.x == 0.5
	assert mid.y == 0.5
	// the Bernstein weights sum to 1 for every t, so the result stays inside the hull
	for t in [f64(0.0), 0.1, 0.25, 0.5, 0.75, 0.9, 1.0]! {
		p := math.cubic_bezier_coords(t, 0.0, 0.25, 0.75, 1.0, 0.0, 2.0, 8.0, 9.0)
		assert p.x >= 0.0 && p.x <= 1.0
		assert p.y >= 0.0 && p.y <= 9.0
	}
}

fn test_cubic_bezier_coords_independent_axes() {
	xc := [f64(0.0), 0.25, 0.75, 1.0]!
	yc := [f64(0.0), 2.0, 8.0, 9.0]!
	for t in [f64(0.0), 0.3, 0.6, 1.0]! {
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
