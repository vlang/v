module builtin

// v_checked_range checks a dynamic integer before conversion to a range subtype.
// Comparing through f64 preserves out-of-range wide unsigned values and rejects
// fractional floats without truncating them into the accepted interval.
@[inline]
pub fn v_checked_range[T](value T, low int, high int) T {
	f := f64(value)
	if !(f >= f64(low) && f <= f64(high)) || f64(int(f)) != f {
		panic('value ${value} outside integer range ${low}..${high}')
	}
	return value
}

// v_checked_range_from validates a dynamic value for a range subtype and returns
// an error instead of panicking when it is outside the inclusive bounds. The range
// type is chosen explicitly by the caller; the f64 input keeps wide integers from
// being truncated before the range check.
@[inline]
pub fn v_checked_range_from[R](value f64, low int, high int) !R {
	if !(value >= f64(low) && value <= f64(high)) {
		return error('value ${value} outside integer range ${low}..${high}')
	}
	converted := int(value)
	if f64(converted) != value {
		return error('value ${value} is not an integer')
	}
	return R(converted)
}

// v_checked_range_input checks a scalar or a complete batch before an array write.
// Returning the original input keeps calls and other side effects single-evaluation.
pub fn v_checked_range_input[T](value T, low int, high int) T {
	$if T is $array {
		for item in value {
			v_checked_range(item, low, high)
		}
	} $else {
		v_checked_range(value, low, high)
	}
	return value
}
