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

// Each function below declares a local struct after the call. There are many of
// them, so that some are transformed by a helper worker, not only by the master.
pub fn local_0() int {
	x := create(n: 0)
	struct Local0 {
		v int
	}

	return x + Local0{ v: 1 }.v
}

pub fn local_1() int {
	x := create(n: 1)
	struct Local1 {
		v int
	}

	return x + Local1{ v: 1 }.v
}

pub fn local_2() int {
	x := create(n: 2)
	struct Local2 {
		v int
	}

	return x + Local2{ v: 1 }.v
}

pub fn local_3() int {
	x := create(n: 3)
	struct Local3 {
		v int
	}

	return x + Local3{ v: 1 }.v
}

pub fn local_4() int {
	x := create(n: 4)
	struct Local4 {
		v int
	}

	return x + Local4{ v: 1 }.v
}

pub fn local_5() int {
	x := create(n: 5)
	struct Local5 {
		v int
	}

	return x + Local5{ v: 1 }.v
}

pub fn local_6() int {
	x := create(n: 6)
	struct Local6 {
		v int
	}

	return x + Local6{ v: 1 }.v
}

pub fn local_7() int {
	x := create(n: 7)
	struct Local7 {
		v int
	}

	return x + Local7{ v: 1 }.v
}

pub fn local_8() int {
	x := create(n: 8)
	struct Local8 {
		v int
	}

	return x + Local8{ v: 1 }.v
}

pub fn local_9() int {
	x := create(n: 9)
	struct Local9 {
		v int
	}

	return x + Local9{ v: 1 }.v
}

pub fn local_10() int {
	x := create(n: 10)
	struct Local10 {
		v int
	}

	return x + Local10{ v: 1 }.v
}

pub fn local_11() int {
	x := create(n: 11)
	struct Local11 {
		v int
	}

	return x + Local11{ v: 1 }.v
}

pub fn local_12() int {
	x := create(n: 12)
	struct Local12 {
		v int
	}

	return x + Local12{ v: 1 }.v
}

pub fn local_13() int {
	x := create(n: 13)
	struct Local13 {
		v int
	}

	return x + Local13{ v: 1 }.v
}

pub fn local_14() int {
	x := create(n: 14)
	struct Local14 {
		v int
	}

	return x + Local14{ v: 1 }.v
}

pub fn local_15() int {
	x := create(n: 15)
	struct Local15 {
		v int
	}

	return x + Local15{ v: 1 }.v
}
