module config

pub struct Limits {
pub mut:
	size  int
	sides []int
}

pub const size = 1
pub const sides = [1, 2]
pub const limits = Limits{
	size:  1
	sides: [1, 2]
}
