module builtin

// v_checked_range checks a dynamic int before conversion to a range subtype.
@[inline]
pub fn v_checked_range(value int, low int, high int) int {
	if value < low || value > high {
		panic('value ${value} outside integer range ${low}..${high}')
	}
	return value
}
