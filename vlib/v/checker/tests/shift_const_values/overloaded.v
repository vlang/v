module shift_const_values

pub type Count = u8

pub fn (a Count) + (_ Count) Count {
	return Count(0)
}

const four = Count(4)
const six = Count(6)
const two = Count(2)

pub const aliased = Count(4) + Count(4)
pub const from_private = four + four
pub const product = six * two
