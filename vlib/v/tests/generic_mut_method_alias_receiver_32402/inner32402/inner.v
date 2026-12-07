module inner32402

pub struct Ctx {
pub mut:
	n int
}

pub fn (mut c Ctx) set[T](status int, v T) {
	c.n = status
}

pub fn (mut c Ctx) set_plain(status int) {
	c.n = status
}

// put updates the original receiver through a generic method.
pub fn (mut c Ctx) put[T](status int, value T) {
	c.n = status
}
