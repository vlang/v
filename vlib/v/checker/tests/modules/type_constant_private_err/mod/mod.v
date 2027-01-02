module mod

pub struct Limits {}

const Limits.secret = 1

// secret uses the private constant.
pub fn secret() int {
	return Limits.secret
}
