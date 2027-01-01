// Experimental arch-specific vector types, enabled by `-d archsimd`.
// They wrap the fixed-width vectors of the portable `simd` module, so the C
// backend reuses vlib/simd/simd.h and V's arm64 backend reuses its NEON lowering.
module archsimd

import simd

$if amd64 || arm64 {
	// Float32x4 holds four f32 lanes (128 bits). Go's counterpart is
	// simd/archsimd.Float32x4.
	pub struct Float32x4 {
		vec simd.F32x4
	}

	// splat_float32x4 broadcasts value into all four lanes.
	pub fn splat_float32x4(value f32) Float32x4 {
		return Float32x4{ vec: simd.splat_f32x4(value) }
	}

	// load_float32x4 loads four lanes from src. It returns an error when src
	// holds fewer than four elements.
	pub fn load_float32x4(src []f32) !Float32x4 {
		return Float32x4{ vec: simd.load_f32x4(src)! }
	}

	// add returns the lane-wise sum of a and b.
	pub fn (a Float32x4) add(b Float32x4) Float32x4 {
		return Float32x4{ vec: a.vec.add(b.vec) }
	}

	// sub returns the lane-wise difference a - b.
	pub fn (a Float32x4) sub(b Float32x4) Float32x4 {
		return Float32x4{ vec: a.vec.sub(b.vec) }
	}

	// mul returns the lane-wise product of a and b.
	pub fn (a Float32x4) mul(b Float32x4) Float32x4 {
		return Float32x4{ vec: a.vec.mul(b.vec) }
	}

	// store writes the four lanes to dst. It returns an error when dst is too
	// short.
	pub fn (v Float32x4) store(mut dst []f32) ! {
		v.vec.store(mut dst)!
	}

	// to_array copies the four lanes into a fixed array.
	pub fn (v Float32x4) to_array() [4]f32 {
		return v.vec.to_array()
	}
}

$if amd64 {
	// Int8x16 holds sixteen i8 lanes (128 bits). Lane arithmetic wraps on
	// overflow, as in Go's simd/archsimd.Int8x16.
	pub struct Int8x16 {
		vec simd.I8x16
	}

	// splat_int8x16 broadcasts value into all sixteen lanes.
	pub fn splat_int8x16(value i8) Int8x16 {
		return Int8x16{ vec: simd.splat_i8x16(value) }
	}

	// load_int8x16 loads sixteen lanes from src. It returns an error when src
	// holds fewer than sixteen elements.
	pub fn load_int8x16(src []i8) !Int8x16 {
		return Int8x16{ vec: simd.load_i8x16(src)! }
	}

	// add returns the lane-wise sum of a and b, wrapping on overflow.
	pub fn (a Int8x16) add(b Int8x16) Int8x16 {
		return Int8x16{ vec: a.vec.add(b.vec) }
	}

	// sub returns the lane-wise difference a - b, wrapping on overflow.
	pub fn (a Int8x16) sub(b Int8x16) Int8x16 {
		return Int8x16{ vec: a.vec.sub(b.vec) }
	}

	// mul returns the lane-wise product of a and b, wrapping on overflow.
	pub fn (a Int8x16) mul(b Int8x16) Int8x16 {
		return Int8x16{ vec: a.vec.mul(b.vec) }
	}

	// store writes the sixteen lanes to dst. It returns an error when dst is
	// too short.
	pub fn (v Int8x16) store(mut dst []i8) ! {
		v.vec.store(mut dst)!
	}

	// to_array copies the sixteen lanes into a fixed array.
	pub fn (v Int8x16) to_array() [16]i8 {
		return v.vec.to_array()
	}

	// Float64x8 holds eight f64 lanes (512 bits). On the C backend with gcc or
	// clang it uses GCC vector extensions: -mavx512f emits ZMM instructions,
	// -mavx2 splits the lanes across YMM registers, and SSE2 splits them further.
	pub struct Float64x8 {
		vec simd.F64x8
	}

	// splat_float64x8 broadcasts value into all eight lanes.
	pub fn splat_float64x8(value f64) Float64x8 {
		return Float64x8{ vec: simd.splat_f64x8(value) }
	}

	// load_float64x8 loads eight lanes from src. It returns an error when src
	// holds fewer than eight elements.
	pub fn load_float64x8(src []f64) !Float64x8 {
		return Float64x8{ vec: simd.load_f64x8(src)! }
	}

	// add returns the lane-wise sum of a and b.
	pub fn (a Float64x8) add(b Float64x8) Float64x8 {
		return Float64x8{ vec: a.vec.add(b.vec) }
	}

	// sub returns the lane-wise difference a - b.
	pub fn (a Float64x8) sub(b Float64x8) Float64x8 {
		return Float64x8{ vec: a.vec.sub(b.vec) }
	}

	// mul returns the lane-wise product of a and b.
	pub fn (a Float64x8) mul(b Float64x8) Float64x8 {
		return Float64x8{ vec: a.vec.mul(b.vec) }
	}

	// store writes the eight lanes to dst. It returns an error when dst is too
	// short.
	pub fn (v Float64x8) store(mut dst []f64) ! {
		v.vec.store(mut dst)!
	}

	// to_array copies the eight lanes into a fixed array.
	pub fn (v Float64x8) to_array() [8]f64 {
		return v.vec.to_array()
	}
}
