module math

$if !freestanding {
	@[noalloc; nosuspend]
	fn C.fmaf(x f32, y f32, z f32) f32

	@[noalloc; nosuspend]
	fn C.truncf(x f32) f32

	@[noalloc; nosuspend]
	fn C.ceilf(x f32) f32

	@[noalloc; nosuspend]
	fn C.floorf(x f32) f32

	@[noalloc; nosuspend]
	fn C.trunc(x f64) f64

	@[noalloc; nosuspend]
	fn C.ceil(x f64) f64

	@[noalloc; nosuspend]
	fn C.floor(x f64) f64

	@[noalloc; nosuspend]
	fn C.nearbyint(x f64) f64

	@[noalloc; nosuspend]
	fn C.nearbyintf(x f32) f32
}

struct OdinRandom {
mut:
	state u64
}

fn (mut r OdinRandom) next_bits() u64 {
	r.state ^= r.state << 13
	r.state ^= r.state >> 7
	r.state ^= r.state << 17
	return r.state
}

fn odin_f32_ulp(got f32, want f32) u64 {
	bg, bw := f32_bits(got), f32_bits(want)
	if is_nan(got) && is_nan(want) {
		return 0
	}
	if bg & fmaf_inf_mask == fmaf_inf_mask || bw & fmaf_inf_mask == fmaf_inf_mask {
		if bg == bw {
			return 0
		}
		return max_u64
	}
	ag := if bg & fmaf_sign_bit != 0 { ~bg } else { bg | fmaf_sign_bit }
	aw := if bw & fmaf_sign_bit != 0 { ~bw } else { bw | fmaf_sign_bit }
	return if ag > aw { u64(ag - aw) } else { u64(aw - ag) }
}

fn odin_f64_ulp(got f64, want f64) u64 {
	if is_nan(got) && is_nan(want) {
		return 0
	}
	if is_inf(got, 0) || is_inf(want, 0) {
		if f64_bits(got) == f64_bits(want) {
			return 0
		}
		return max_u64
	}
	bg, bw := f64_bits(got), f64_bits(want)
	ag := if bg & sign_mask != 0 { ~bg } else { bg | sign_mask }
	aw := if bw & sign_mask != 0 { ~bw } else { bw | sign_mask }
	return if ag > aw { ag - aw } else { aw - ag }
}

const odin_f32_grid = [
	u32(0x00000000),
	0x80000000,
	0x00000001,
	0x80000001,
	0x007fffff,
	0x807fffff,
	0x00800000,
	0x80800000,
	0x00800001,
	0x3f800000,
	0xbf800000,
	0x3f800001,
	0x3f7fffff,
	0x3f000000,
	0xbf000000,
	0x40000000,
	0xc0000000,
	0x40490fdb,
	0x7f7fffff,
	0xff7fffff,
	0x7f800000,
	0xff800000,
	0x7fc00000,
]!

// odin_fmaf_check compares fmaf against an exact binary64 software FMA
// reference and, on hosted builds, also against the C fmaf. For binary32
// operands, the exact product fits in 48 bits so one binary64 FMA followed by
// one rounding to binary32 is exact. Some hosted fmaf implementations have
// tie-direction or signed-zero bugs near subnormal results, so the C result is
// reported rather than treated as authoritative.
fn odin_fmaf_check(x f32, y f32, z f32) bool {
	want := f32(fma_software(f64(x), f64(y), f64(z)))
	got := fmaf(x, y, z)
	if is_nan(want) {
		assert is_nan(got), 'fmaf(${f32_bits(x).hex()}, ${f32_bits(y).hex()}, ${f32_bits(z).hex()}): expected NaN'
		return false
	}
	assert f32_bits(got) == f32_bits(want), 'fmaf(${f32_bits(x).hex()}, ${f32_bits(y).hex()}, ${f32_bits(z).hex()}): ${f32_bits(got).hex()} != ${f32_bits(want).hex()}'
	return f32_bits(C.fmaf(x, y, z)) != f32_bits(want)
}

fn test_odin_fmaf_matches_exact_reference_and_libm() {
	$if !freestanding {
		mut checks := 0
		mut libm_mismatches := 0
		for xb in odin_f32_grid {
			for yb in odin_f32_grid {
				for zb in odin_f32_grid {
					if odin_fmaf_check(f32_from_bits(xb), f32_from_bits(yb), f32_from_bits(zb)) {
						libm_mismatches++
					}
					checks++
				}
			}
		}
		mut random := OdinRandom{ state: 0x5deece66d9b7321f }
		for _ in 0 .. 20000 {
			xb, yb, zb := u32(random.next_bits()), u32(random.next_bits()), u32(random.next_bits())
			x, y, z := f32_from_bits(xb), f32_from_bits(yb), f32_from_bits(zb)
			if is_nan(x) || is_nan(y) || is_nan(z) {
				continue
			}
			if odin_fmaf_check(x, y, z) {
				libm_mismatches++
			}
			checks++
		}
		// Exact cancellation cases where a rounded product would lose the residual.
		for _ in 0 .. 5000 {
			xb, yb := u32(random.next_bits()), u32(random.next_bits())
			x, y := f32_from_bits(xb), f32_from_bits(yb)
			if !is_finite(f64(x)) || !is_finite(f64(y)) {
				continue
			}
			product := f64(x) * f64(y)
			if is_inf(product, 0) || product == 0 {
				continue
			}
			z := f32(-product)
			if !is_finite(f64(z)) {
				continue
			}
			if odin_fmaf_check(x, y, z) {
				libm_mismatches++
			}
			checks++
		}
		assert checks > 30000
		eprintln('fmaf: ${checks} exact-reference checks passed, hosted C fmaf differed on ${libm_mismatches}')
	}
}

fn odin_rounding_f64_grid() []f64 {
	mut values := [f64(0), -0.0, 0.25, -0.25, 0.5, -0.5, 0.9999999999999999, 1.0, -1.0, 1.5, -1.5,
		2.5, -2.5, 3.5, -3.5, 4503599627370495.5, -4503599627370495.5, 4503599627370496.0,
		-4503599627370496.0, 9007199254740991.0, -9007199254740991.0, max_f64, -max_f64, inf(1),
		inf(-1), nan()]
	for exponent in -1074 .. 1024 {
		if exponent % 17 != 0 {
			continue
		}
		p := f64_from_bits(u64(exponent + 1023) << shift)
		values << p
		values << -p
		values << p * 1.5
		values << -p * 1.5
	}
	return values
}

fn test_odin_rounding_matches_libm_across_grid() {
	$if !freestanding {
		values := odin_rounding_f64_grid()
		for x in values {
			assert f64_bits(nearbyint(x)) == f64_bits(C.nearbyint(x)), 'nearbyint(${f64_bits(x).hex()})'
			assert f64_bits(trunc(x)) == f64_bits(C.trunc(x)), 'trunc(${f64_bits(x).hex()})'
			assert f64_bits(ceil(x)) == f64_bits(C.ceil(x)), 'ceil(${f64_bits(x).hex()})'
			assert f64_bits(floor(x)) == f64_bits(C.floor(x)), 'floor(${f64_bits(x).hex()})'
			fx := f32(x)
			assert f32_bits(nearbyintf(fx)) == f32_bits(C.nearbyintf(fx)), 'nearbyintf(${f32_bits(fx).hex()})'
			assert f32_bits(truncf(fx)) == f32_bits(C.truncf(fx)), 'truncf(${f32_bits(fx).hex()})'
			assert f32_bits(ceilf(fx)) == f32_bits(C.ceilf(fx)), 'ceilf(${f32_bits(fx).hex()})'
			assert f32_bits(floorf(fx)) == f32_bits(C.floorf(fx)), 'floorf(${f32_bits(fx).hex()})'
		}
		// Binary32 subnormals and midpoints across the entire exponent range.
		for exponent in 0 .. 255 {
			for frac in [u32(0), 1, 0x3fffff, 0x400000, 0x400001, 0x7fffff] {
				bits := (u32(exponent) << 23) | frac
				for sign in [u32(0), u32(0x80000000)] {
					fx := f32_from_bits(bits | sign)
					assert f32_bits(nearbyintf(fx)) == f32_bits(C.nearbyintf(fx)), 'nearbyintf(${(bits | sign).hex()})'
					assert f32_bits(truncf(fx)) == f32_bits(C.truncf(fx)), 'truncf(${(bits | sign).hex()})'
					assert f32_bits(ceilf(fx)) == f32_bits(C.ceilf(fx)), 'ceilf(${(bits | sign).hex()})'
					assert f32_bits(floorf(fx)) == f32_bits(C.floorf(fx)), 'floorf(${(bits | sign).hex()})'
				}
			}
		}
	}
}

fn test_odin_pure_trig_matches_libm_within_few_ulp() {
	$if !freestanding {
		mut max_sin := u64(0)
		mut max_cos := u64(0)
		mut max_sin_normal := u64(0)
		mut max_cos_normal := u64(0)
		mut max_sincos_sin := u64(0)
		mut max_sincos_cos := u64(0)
		mut checks := 0
		for i in -5000 .. 5001 {
			x := f64(i) * 0.19739637270783852 // irrational-ish stride to avoid aliasing
			for s in [x, -x] {
				want_sin, want_cos := C.sin(s), C.cos(s)
				got_sin, got_cos := pure_sin(s), pure_cos(s)
				d_sin := odin_f64_ulp(got_sin, want_sin)
				d_cos := odin_f64_ulp(got_cos, want_cos)
				if d_sin > max_sin {
					max_sin = d_sin
				}
				if d_cos > max_cos {
					max_cos = d_cos
				}
				if abs(want_sin) >= 0.01 && d_sin > max_sin_normal {
					max_sin_normal = d_sin
				}
				if abs(want_cos) >= 0.01 && d_cos > max_cos_normal {
					max_cos_normal = d_cos
				}
				sc_sin, sc_cos := pure_sincos(s)
				max_sincos_sin = if odin_f64_ulp(sc_sin, want_sin) > max_sincos_sin {
					odin_f64_ulp(sc_sin, want_sin)
				} else {
					max_sincos_sin
				}
				max_sincos_cos = if odin_f64_ulp(sc_cos, want_cos) > max_sincos_cos {
					odin_f64_ulp(sc_cos, want_cos)
				} else {
					max_sincos_cos
				}
				checks++
			}
		}
		// Large-angle Payne-Hanek cases, including near multiples of pi/2.
		for exponent in 20 .. 1023 {
			base := f64_from_bits(u64(exponent) << shift)
			for mult in [f64(1.0), 1.0000000000000002, 1.5, pi_2, pi_4, 3.0] {
				x := base * mult
				if is_inf(x, 0) {
					continue
				}
				got_sin, got_cos := pure_sin(x), pure_cos(x)
				want_sin, want_cos := C.sin(x), C.cos(x)
				d1 := odin_f64_ulp(got_sin, want_sin)
				d2 := odin_f64_ulp(got_cos, want_cos)
				if d1 > 4 || d2 > 4 {
					assert false, 'large angle ${x}: sin ulp ${d1}, cos ulp ${d2}'
				}
				checks++
			}
		}
		eprintln('pure trig max ulp: sin=${max_sin}, cos=${max_cos}, normal sin=${max_sin_normal}, normal cos=${max_cos_normal}, sincos=(${max_sincos_sin}, ${max_sincos_cos})')
		assert max_sin_normal <= 4, 'pure_sin normal max ulp ${max_sin_normal}'
		assert max_cos_normal <= 4, 'pure_cos normal max ulp ${max_cos_normal}'
		assert max_sin <= 64, 'pure_sin max ulp ${max_sin}'
		assert max_cos <= 64, 'pure_cos max ulp ${max_cos}'
		assert max_sincos_sin <= 64, 'pure_sincos sin max ulp ${max_sincos_sin}'
		assert max_sincos_cos <= 64, 'pure_sincos cos max ulp ${max_sincos_cos}'
		assert checks > 10000
	}
}

fn test_odin_pure_exp_matches_libm_within_few_ulp() {
	$if !freestanding {
		mut max_ulp := u64(0)
		mut checks := 0
		for i in -7500 .. 7100 {
			x := f64(i) * 0.1
			want := C.exp(x)
			got := pure_exp(x)
			d := odin_f64_ulp(got, want)
			if d > max_ulp {
				max_ulp = d
			}
			checks++
		}
		for x in [f64(-745.1332191019412), -745.0, -744.0, -708.3964185322641, 709.782712893384,
			709.7827128933839, 0.0, -0.0, max_f64, -max_f64] {
			d := odin_f64_ulp(pure_exp(x), C.exp(x))
			if d > max_ulp {
				max_ulp = d
			}
			checks++
		}
		assert max_ulp <= 4, 'pure_exp max ulp ${max_ulp}'
		assert checks > 14000
		eprintln('pure exp max ulp: ${max_ulp}')
	}
}

fn test_odin_pure_pow_matches_libm_within_few_ulp() {
	$if !freestanding {
		mut max_ulp := u64(0)
		mut worst_x := f64(0)
		mut worst_y := f64(0)
		mut checks := 0
		bases := [f64(0.001), 0.1, 0.5, 0.75, 0.999, 1.0, 1.001, 1.5, 2.0, 3.0, 10.0, 100.0, 1e30,
			1e-30, 1.7976931348623157e+308, 5e-324]
		exps := [f64(-100.0), -10.5, -3.0, -1.5, -0.5, -0.25, 0.0, 0.25, 0.5, 1.0, 1.5, 3.0, 10.5,
			100.0, 0.0001]
		for x in bases {
			for y in exps {
				want := C.pow(x, y)
				if !is_finite(want) || want == 0 {
					continue
				}
				got := pure_pow(x, y)
				d := odin_f64_ulp(got, want)
				if d > max_ulp {
					max_ulp = d
					worst_x, worst_y = x, y
				}
				checks++
			}
		}
		mut random := OdinRandom{ state: 0x123456789abcdef0 }
		for _ in 0 .. 5000 {
			// Positive finite bases and moderate exponents to keep both results
			// in the normal range.
			x := f64_from_bits((random.next_bits() % u64(0x7fdfffffffffffff)) | u64(0x0010000000000000))
			y := f64(int(random.next_bits() % 20001) - 10000) / 100.0
			want := C.pow(x, y)
			if !is_finite(want) || want < 1e-290 {
				continue
			}
			d := odin_f64_ulp(pure_pow(x, y), want)
			if d > max_ulp {
				max_ulp = d
				worst_x, worst_y = x, y
			}
			checks++
		}
		eprintln('pure pow max ulp: ${max_ulp} over ${checks} cases, worst (${worst_x}, ${worst_y})')
		assert max_ulp <= 64, 'pure_pow max ulp ${max_ulp}'
		assert checks > 400
	}
}
