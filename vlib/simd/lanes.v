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

// scan_add returns the inclusive prefix sums of the lanes of v, wrapping on
// integer overflow. It takes log2(lane count) shift-and-add steps, as in Odin's
// core:simd. For float vectors, addition order can differ from a running total.
@[direct_array_access]
pub fn scan_add[T](v T) T {
	mut r := v
	lanes := v.values.len
	for shift := 1; shift < lanes; shift *= 2 {
		r += lanes_shift_right(r, shift)
	}
	return r
}
