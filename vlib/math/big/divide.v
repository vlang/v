module big

// DivideMode selects how Integer.divide rounds a non-exact quotient.
pub enum DivideMode {
	// trunc rounds toward zero, matching `/` and `%`.
	trunc
	// floor rounds toward negative infinity.
	floor
	// round rounds to the nearest integer; halfway cases round away from zero.
	round
	// ceil rounds toward positive infinity.
	ceil
}

// divide returns the quotient of `a` divided by `b`, rounded according to `mode`.
// It computes a truncated quotient and remainder first, then adjusts the quotient
// using the remainder's magnitude. Like `/`, divide panics if `b` is zero.
pub fn (a Integer) divide(b Integer, mode DivideMode) Integer {
	q, r := a.div_mod(b)
	if r.signum == 0 {
		return q
	}
	negative := (a.signum < 0) != (b.signum < 0)
	match mode {
		.trunc {
			return q
		}
		.floor {
			if negative {
				return q - one_int
			}
			return q
		}
		.ceil {
			if negative {
				return q
			}
			return q + one_int
		}
		.round {
			abs_r := r.abs()
			if abs_r + abs_r < b.abs() {
				return q
			}
			if negative {
				return q - one_int
			}
			return q + one_int
		}
	}
	return q
}
