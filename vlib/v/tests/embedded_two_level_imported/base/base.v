module base

pub struct Base {
pub mut:
	n int
}

pub fn (mut b Base) setup() ! {
	b.n = 5
}
