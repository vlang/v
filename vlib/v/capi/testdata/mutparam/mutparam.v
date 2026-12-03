module mutparam

pub struct Counter {
pub mut:
	n int
}

pub fn mutate(mut c Counter) {
	c.n = 42
}

pub fn get(c &Counter) int {
	return c.n
}
