import math
import math.vec

fn test_vec_eq_approx_mixes_absolute_and_relative_tolerances() {
	a := vec.vec2(0.0, 1000000.0)
	assert a.eq_approx[f64, f64](vec.vec2(0.0, 1000000.1), 1e-6)
	assert !a.eq_approx[f64, f64](vec.vec2(0.0, 1000002.0), 1e-6)
	b := vec.vec3(0.0, 0.0, 1000000.0)
	assert b.eq_approx[f64, f64](vec.vec3(0.0, 1e-7, 1000000.1), 1e-6)
	c := vec.vec4(0.0, 0.0, 0.0, 8.0)
	assert c.eq_approx[f64, f64](vec.vec4(0.0, 0.0, 0.125, 7.0), 0.125)
}

fn test_vec3_extreme_lengths() {
	for scale in [f32(1e20), f32(1e-30)] {
		v := vec.vec3[f32](3 * scale, 0, 4 * scale)
		assert math.abs(f64(v.magnitude()) / (5 * f64(scale)) - 1) < 1e-6
		assert math.abs(v.normalize().z - 0.8) < 1e-6
	}
	for scale in [1e300, 1e-300] {
		v := vec.vec3(3 * scale, 0.0, 4 * scale)
		assert math.abs(v.magnitude() / (5 * scale) - 1) < 1e-14
		assert math.abs(v.normalize().x - 0.6) < 1e-14
	}
}

fn test_vec4_extreme_lengths() {
	for scale in [f32(1e20), f32(1e-30)] {
		v := vec.vec4[f32](0, 3 * scale, 0, 4 * scale)
		assert math.abs(f64(v.magnitude()) / (5 * f64(scale)) - 1) < 1e-6
		assert math.abs(v.normalize().w - 0.8) < 1e-6
	}
	for scale in [1e300, 1e-300] {
		v := vec.vec4(0.0, 3 * scale, 0.0, 4 * scale)
		assert math.abs(v.magnitude() / (5 * scale) - 1) < 1e-14
		assert math.abs(v.normalize().y - 0.6) < 1e-14
	}
}

fn test_normalize_when_length_is_not_representable() {
	for scale in [math.max_f64, math.f64_from_bits(1)] {
		a := vec.vec3(scale, scale, scale).normalize()
		b := vec.vec4(scale, scale, scale, scale).normalize()
		assert math.abs(a.magnitude() - 1) < 1e-14
		assert b.w == 0.5
	}
}
