module builtin

// v_checked_range checks a dynamic int before conversion to a range subtype.
@[inline]
pub fn v_checked_range(value int, low int, high int) int {
	if value < low || value > high {
		panic('value ${value} outside integer range ${low}..${high}')
	}
	return value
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
