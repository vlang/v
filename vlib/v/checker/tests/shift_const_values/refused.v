module shift_const_values

pub enum WideCount as u128 {
	large = u128(1) << 64
	small = 1
}

// A constant of an enum type, named like one of the enum's members, is not that member.
pub const large = WideCount.small

// Too large for `u8`: a loop or if-guard variable named like this module is not the module.
pub const too_big = 100

// This module's own constant, not the builtin that the main module also shadows.
const max_u8 = 2

pub fn shift_by_own_max_u8[T](x T) T {
	return x << max_u8
}
