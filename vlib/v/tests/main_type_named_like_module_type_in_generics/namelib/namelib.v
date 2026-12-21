module namelib

pub struct Config[T] {
pub:
	n int
}

pub fn check[T](cfg Config[T]) int {
	return run[T](cfg)
}

fn run[T](cfg Config[T]) int {
	return cfg.n
}

pub interface Gen[T] {
	draw() !T
}

pub fn sample[T](g Gen[T]) T {
	return g.draw() or { panic(err) }
}

struct Json {}
