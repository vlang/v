module deps

pub const size = 3
pub const items = [5, 6, 7]

pub struct Conf {
pub:
	level int
}

pub const conf = Conf{ level: 9 }

pub fn twice(n int) int {
	return n * 2
}

pub enum Kind {
	small
	large
	pick
}

pub type Alias = Kind

// Kind.pick has the name of a value of the enum.
pub fn Kind.pick() Kind {
	return .large
}

pub struct Item {
pub:
	size int
}

pub fn make() Item {
	return Item{ size: 4 }
}
