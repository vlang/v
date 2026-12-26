module main

import math
import simd

fn test_f32x4_arithmetic() {
	a := simd.f32x4(1, 4, 9, 16)
	b := simd.broadcast_f32x4(2)
	assert (a + b).to_array() == [f32(3), 6, 11, 18]!
	assert (a - b).to_array() == [f32(-1), 2, 7, 14]!
	assert (a * b).to_array() == [f32(2), 8, 18, 32]!
	assert (a / b).to_array() == [f32(0.5), 2, 4.5, 8]!
	assert a.sqrt().to_array() == [f32(1), 2, 3, 4]!
	assert a.mul_add(b, simd.broadcast_f32x4(1)).to_array() == [f32(3), 9, 19, 33]!
	assert a.sum() == 30
}

fn test_f32x4_load_store_and_tail() {
	src := [f32(1), 2, 3, 4, 5]
	v := simd.load_f32x4(src) or { panic(err) }
	mut dst := [f32(0), 0, 0, 0, 0]
	v.store(mut dst) or { panic(err) }
	assert dst == [f32(1), 2, 3, 4, 0]
	part := simd.load_f32x4_part(src[3..]) or { panic(err) }
	assert part.to_array() == [f32(4), 5, 0, 0]!
	mut tail := [f32(0), 0]
	part.store_part(mut tail) or { panic(err) }
	assert tail == [f32(4), 5]
	assert (simd.load_f32x4_part([]f32{}) or { panic(err) }).to_array() == [4]f32{}
}

fn test_f32x4_rejects_invalid_lengths() {
	mut failed := false
	simd.load_f32x4([f32(1), 2, 3]) or { failed = true }
	assert failed
	failed = false
	simd.load_f32x4_part([f32(1), 2, 3, 4, 5]) or { failed = true }
	assert failed
	mut short := [f32(0), 0, 0]
	failed = false
	simd.f32x4(1, 2, 3, 4).store(mut short) or { failed = true }
	assert failed
	mut long := [f32(0), 0, 0, 0, 0]
	failed = false
	simd.f32x4(1, 2, 3, 4).store_part(mut long) or { failed = true }
	assert failed
}

fn test_fma_is_fused() {
	// (1 + 2^-23) * (1 - 2^-23) is 1 - 2^-46, which the unfused product rounds
	// to 1.0 before the subtraction, so only a fused operation keeps it.
	x := f32(1.0 + math.pow(2, -23))
	y := f32(1.0 - math.pow(2, -23))
	a := simd.f32x4(x, 0, 0, 0)
	b := simd.f32x4(y, 0, 0, 0)
	c := simd.f32x4(-1.0, 0, 0, 0)
	assert a.fma(b, c).to_array()[0] == f32(-math.pow(2, -46))
	// x * 1.5 is a midpoint. The tiny negative addend is lost by f64
	// rounding, which would then round up instead of down when narrowed.
	below := a.fma(simd.splat_f32x4(1.5), simd.splat_f32x4(f32(-math.pow(2, -60))))
	assert math.f32_bits(below.to_array()[0]) == 0x3fc00001
	xa := 1.0 + math.pow(2, -52)
	ya := 1.0 - math.pow(2, -52)
	da := simd.f64x2(xa, 0)
	db := simd.f64x2(ya, 0)
	dc := simd.f64x2(-1.0, 0)
	assert da.fma(db, dc).to_array()[0] == -math.pow(2, -104)
	// The fused 0*inf + 1 is NaN, like the exact expression.
	assert math.is_nan(simd.f32x4(0, 0, 0, 0).fma(simd.splat_f32x4(f32(math.inf(1))),
		simd.f32x4(1, 0, 0, 0))[0])
}
