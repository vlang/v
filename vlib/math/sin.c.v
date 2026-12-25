module math

@[noalloc; nosuspend]
fn C.cos(x f64) f64

@[noalloc; nosuspend]
fn C.sin(x f64) f64

@[noalloc; nosuspend]
fn C.cosf(x f32) f32

@[noalloc; nosuspend]
fn C.sinf(x f32) f32

// cos calculates cosine in radians (float64)
@[inline]
pub fn cos(a f64) f64 {
	$if vmath_pure ? {
		return cos_pure(a)
	} $else {
		return C.cos(a)
	}
}

// sin calculates sine in radians (float64)
@[inline]
pub fn sin(a f64) f64 {
	$if vmath_pure ? {
		return sin_pure(a)
	} $else {
		return C.sin(a)
	}
}

// cosf calculates cosine in radians (float32)
@[inline]
pub fn cosf(a f32) f32 {
	$if vmath_pure ? {
		return f32(cos_pure(f64(a)))
	} $else {
		return C.cosf(a)
	}
}

// sinf calculates sine in radians (float32)
@[inline]
pub fn sinf(a f32) f32 {
	$if vmath_pure ? {
		return f32(sin_pure(f64(a)))
	} $else {
		return C.sinf(a)
	}
}
