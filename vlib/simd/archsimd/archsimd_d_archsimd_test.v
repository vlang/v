module main

import simd.archsimd

fn test_feature_probes() {
	$if !amd64 {
		assert !archsimd.x86.avx()
		assert !archsimd.x86.avx2()
		assert !archsimd.x86.avx512()
	}
	$if arm64 {
		assert archsimd.arm64.neon()
	} $else {
		assert !archsimd.arm64.neon()
	}
}

// V test discovery compiles all *_test.v files regardless of the `_d_archsimd`
// filename gate, so the API-dependent tests need an explicit comptime guard.
$if archsimd ? {
	$if amd64 || arm64 {
		fn test_float32x4_arithmetic() {
			two := archsimd.splat_float32x4(2)
			v := archsimd.load_float32x4([f32(1), 2, 3, 4])!
			assert (two.add(v)).to_array() == [f32(3), 4, 5, 6]!
			assert (two.sub(v)).to_array() == [f32(1), 0, -1, -2]!
			assert (two.mul(v)).to_array() == [f32(2), 4, 6, 8]!
		}

		fn test_float32x4_load_store() {
			src := [f32(1), 2, 3, 4, 5]
			v := archsimd.load_float32x4(src)!
			mut dst := [f32(0), 0, 0, 0, 0]
			v.store(mut dst)!
			assert dst == [f32(1), 2, 3, 4, 0]
			mut failed := false
			archsimd.load_float32x4([f32(1), 2, 3]) or { failed = true }
			assert failed
			failed = false
			mut short := [f32(0), 0, 0]
			v.store(mut short) or { failed = true }
			assert failed
		}
	}

	$if amd64 {
		fn test_int8x16_arithmetic() {
			three := archsimd.splat_int8x16(3)
			v := archsimd.load_int8x16([]i8{len: 16, init: i8(index + 1)})!
			assert (three.add(v)).to_array() == [i8(4), 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15,
				16, 17, 18, 19]!
			assert (three.sub(v)).to_array() == [i8(2), 1, 0, -1, -2, -3, -4, -5, -6, -7, -8, -9,
				-10, -11, -12, -13]!
			assert (three.mul(v)).to_array() == [i8(3), 6, 9, 12, 15, 18, 21, 24, 27, 30, 33, 36,
				39, 42, 45, 48]!
			// Integer lanes wrap on overflow.
			wrapped := archsimd.splat_int8x16(16).mul(archsimd.splat_int8x16(8))
			assert wrapped.to_array() == [16]i8{init: -128}
		}

		fn test_int8x16_load_store() {
			v := archsimd.load_int8x16([]i8{len: 16, init: i8(index)})!
			mut dst := []i8{len: 16}
			v.store(mut dst)!
			assert dst == []i8{len: 16, init: i8(index)}
			mut failed := false
			archsimd.load_int8x16([]i8{len: 15}) or { failed = true }
			assert failed
		}

		fn test_float64x8_arithmetic() {
			two := archsimd.splat_float64x8(2)
			v := archsimd.load_float64x8([]f64{len: 8, init: f64(index + 1)})!
			assert (two.add(v)).to_array() == [f64(3), 4, 5, 6, 7, 8, 9, 10]!
			assert (two.sub(v)).to_array() == [f64(1), 0, -1, -2, -3, -4, -5, -6]!
			assert (two.mul(v)).to_array() == [f64(2), 4, 6, 8, 10, 12, 14, 16]!
		}

		fn test_float64x8_load_store() {
			v := archsimd.load_float64x8([]f64{len: 8, init: f64(index + 1)})!
			mut dst := []f64{len: 8}
			v.store(mut dst)!
			assert dst == []f64{len: 8, init: f64(index + 1)}
			mut failed := false
			archsimd.load_float64x8([]f64{len: 7}) or { failed = true }
			assert failed
		}
	}
}
