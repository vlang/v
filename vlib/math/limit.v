// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module math

// maxof returns the maximum value of the type `T`
@[inline]
pub fn maxof[T]() T {
	$if T is i8 {
		return max_i8
	} $else $if T is i16 {
		return max_i16
	} $else $if T is i32 {
		return max_i32
	} $else $if T is i32 {
		return max_i32
	} $else $if T is i64 {
		return max_i64
	} $else $if T is u8 {
		return max_u8
	} $else $if T is u16 {
		return max_u16
	} $else $if T is u32 {
		return max_u32
	} $else $if T is u64 {
		return max_u64
	} $else $if T is f32 {
		return max_f32
	} $else $if T is f64 {
		return max_f64
	} $else $if T is int {
		return max_int
	} $else {
		panic('A maximum value of the type `' + typeof[T]().name + '` is not defined.')
	}
}

// checked_cast returns `x` converted to the integer type `U`, or `none` if
// `x` is outside the range of `U`, where a plain `U(x)` cast would silently
// wrap or truncate. Only integer types up to 64 bits are supported.
@[inline]
pub fn checked_cast[T, U](x T) ?U {
	$if (T is i8 || T is i16 || T is i32 || T is i64 || T is int || T is u8 || T is u16 || T is u32 || T is u64) && (U is i8 || U is i16 || U is i32 || U is i64 || U is int || U is u8 || U is u16 || U is u32 || U is u64) {
	} $else {
		$compile_error('math: checked_cast only supports integer types up to 64 bits')
	}
	v := i128(x)
	if v < i128(minof[U]()) || v > i128(maxof[U]()) {
		return none
	}
	return U(x)
}

// minof returns the minimum value of the type `T`
@[inline]
pub fn minof[T]() T {
	$if T is i8 {
		return min_i8
	} $else $if T is i16 {
		return min_i16
	} $else $if T is i32 {
		return min_i32
	} $else $if T is i32 {
		return min_i32
	} $else $if T is i64 {
		return min_i64
	} $else $if T is u8 {
		return min_u8
	} $else $if T is u16 {
		return min_u16
	} $else $if T is u32 {
		return min_u32
	} $else $if T is u64 {
		return min_u64
	} $else $if T is f32 {
		return -max_f32
	} $else $if T is f64 {
		return -max_f64
	} $else $if T is int {
		return min_int
	} $else {
		panic('A minimum value of the type `' + typeof[T]().name + '` is not defined.')
	}
}
