module calc

@[params]
pub struct Opts {
pub:
	n int = 4
}

const create = build

fn build(o Opts) int {
	return o.n + 1000
}

// A constant holding a function with a `@[params]` struct must be callable as a
// function value both with and without the trailing struct argument.
pub fn get_from_return() int {
	return create(n: 6)
}

pub fn get_from_assign() int {
	x := create(n: 6)
	return x
}

pub fn get_from_interpolation() string {
	return '${create()} ${create(n: 6)}'
}
