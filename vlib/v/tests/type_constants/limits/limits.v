module limits

pub struct Limits {}

pub const Limits.max = 4
pub const Limits.label = 'limits'
pub const Limits.half = Limits.max / 2
pub const Limits.table = [Limits.max, Limits.half]

const Limits.secret = 9

pub enum Level {
	low
	high
}

pub const Level.default = Level.high

// secret returns a private type constant.
pub fn secret() int {
	return Limits.secret
}

// buffer returns an array whose length is a type constant.
pub fn buffer() [Limits.max]int {
	return [Limits.max]int{init: index}
}

// max_of returns the `max` constant of any type.
pub fn max_of[T]() int {
	return T.max
}

// label_of returns the `label` constant of the type of a value.
pub fn label_of[T](_ T) string {
	label := T.label
	return '${label}:${T.label.len}'
}
