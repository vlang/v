// lanes_shift_left/right and scan_add are portable lane-level operations on
// V's fixed-size SIMD vector types.
module simd

// lanes_shift_left shifts the lanes of v toward lane 0 by n positions, filling
// the vacated high lanes with zero. n is clamped to the lane count.
@[direct_array_access]
pub fn lanes_shift_left[T](v T, n int) T {
	mut r := T{}
	lanes := v.values.len
	if n <= 0 {
		return v
	}
	if n >= lanes {
		return r
	}
	for i in 0 .. lanes - n {
		r.values[i] = v.values[i + n]
	}
	return r
}

// lanes_shift_right shifts the lanes of v away from lane 0 by n positions,
// filling the vacated low lanes with zero. n is clamped to the lane count.
@[direct_array_access]
pub fn lanes_shift_right[T](v T, n int) T {
	mut r := T{}
	lanes := v.values.len
	if n <= 0 {
		return v
	}
	if n >= lanes {
		return r
	}
	for i in n .. lanes {
		r.values[i] = v.values[i - n]
	}
	return r
}

// scan_add returns the inclusive prefix sums of the lanes of v. It adds in lane
// order, so the last lane equals `v.sum()`, and wraps on integer overflow.
// Masks are rejected at compile time.
@[direct_array_access]
pub fn scan_add[T](v T) T {
	$if T in [Mask8x8, Mask8x16, Mask8x32, Mask8x64, Mask16x4, Mask16x8, Mask16x16, Mask16x32, Mask32x2, Mask32x4, Mask32x8, Mask32x16, Mask64x2, Mask64x4, Mask64x8] {
		$compile_error('simd.scan_add(): masks have no lane sums, use a numeric vector')
	}
	mut r := v
	for i in 1 .. v.values.len {
		r.values[i] += r.values[i - 1]
	}
	return r
}
