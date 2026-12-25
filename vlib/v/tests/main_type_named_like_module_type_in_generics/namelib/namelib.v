module namelib

pub struct Config[T] {
pub:
	n    int
	list []T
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

pub fn (c Config[T]) index() T {
	return c.list[0]
}

pub fn (c Config[T]) index_local() T {
	x := c.list[0]
	return x
}

pub fn (c Config[T]) iterate() T {
	for x in c.list {
		return x
	}
	panic('empty list')
}

pub fn (c Config[T]) forward() T {
	return c.index()
}

pub fn index_fn[T](c Config[T]) T {
	return c.list[0]
}

pub fn nested[T](c Config[Config[T]]) T {
	return nested_index[T](c)
}

fn nested_index[T](c Config[Config[T]]) T {
	return c.list[0].list[0]
}

struct Json {}
