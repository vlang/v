module generic_struct_arg_iface_module

// A generic struct specialized with a module-qualified generic struct among
// its arguments, whose method is reached through a generic interface. The
// dispatch must call the method by the same C name it is emitted under.
pub struct Pair[X, Y] {
pub:
	x X
	y Y
}

pub struct Total {
pub:
	n int
}

interface Source[T] {
	get() T
}

struct Num {}

fn (n Num) get() int {
	return 4
}

struct Items {}

fn (i Items) get() []int {
	return [1, 2, 3]
}

struct Pairs {}

fn (p Pairs) get() Pair[int, int] {
	return Pair[int, int]{2, 3}
}

struct Mapped[A, B] {
	inner Source[A]
	f     fn (A) B = unsafe { nil }
}

fn (m Mapped[A, B]) get() B {
	return m.f(m.inner.get())
}

fn mapped[A, B](inner Source[A], f fn (A) B) Source[B] {
	return Mapped[A, B]{
		inner: inner
		f:     f
	}
}

// A builtin, then a generic struct.
pub fn twin() Pair[int, int] {
	s := mapped[int, Pair[int, int]](Num{}, fn (n int) Pair[int, int] {
		return Pair[int, int]{n, n}
	})
	return s.get()
}

// An array, then a generic struct.
pub fn first_and_len() Pair[[]int, int] {
	s := mapped[[]int, Pair[[]int, int]](Items{}, fn (xs []int) Pair[[]int, int] {
		return Pair[[]int, int]{xs, xs.len}
	})
	return s.get()
}

// A generic struct first, then a builtin.
pub fn sum() int {
	s := mapped[Pair[int, int], int](Pairs{}, fn (p Pair[int, int]) int {
		return p.x + p.y
	})
	return s.get()
}

// A generic struct first, then a plain module struct.
pub fn total() Total {
	s := mapped[Pair[int, int], Total](Pairs{}, fn (p Pair[int, int]) Total {
		return Total{p.x + p.y}
	})
	return s.get()
}
