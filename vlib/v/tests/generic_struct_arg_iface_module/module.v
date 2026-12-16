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

struct PairMap {}

fn (p PairMap) get() map[string]Pair[int, int] {
	return {
		'k': Pair[int, int]{2, 3}
	}
}

// A builtin, then a map whose value is a generic struct.
pub fn keyed() map[string]Pair[int, int] {
	s := mapped[int, map[string]Pair[int, int]](Num{}, fn (n int) map[string]Pair[int, int] {
		return {
			'k': Pair[int, int]{n, n + 1}
		}
	})
	return s.get()
}

// A map whose value is a generic struct, then a builtin.
pub fn keyed_sum() int {
	s := mapped[map[string]Pair[int, int], int](PairMap{}, fn (m map[string]Pair[int, int]) int {
		p := m['k'] or { Pair[int, int]{} }
		return p.x + p.y
	})
	return s.get()
}

// A builtin, then a pointer to a generic struct.
pub fn boxed() &Pair[int, int] {
	s := mapped[int, &Pair[int, int]](Num{}, fn (n int) &Pair[int, int] {
		return &Pair[int, int]{n, n * 2}
	})
	return s.get()
}

// Two instantiations that differ only in the generic struct's arguments.
pub fn int_pair() Pair[int, int] {
	s := mapped[int, Pair[int, int]](Num{}, fn (n int) Pair[int, int] {
		return Pair[int, int]{n, 1}
	})
	return s.get()
}

pub fn string_pair() Pair[int, string] {
	s := mapped[int, Pair[int, string]](Num{}, fn (n int) Pair[int, string] {
		return Pair[int, string]{n, 'four'}
	})
	return s.get()
}

pub type Count = int

pub struct Circle {
pub:
	r int
}

pub struct Square {
pub:
	side int
}

pub type Shape = Circle | Square

struct Counter {}

fn (c Counter) get() Count {
	return Count(4)
}

struct Shaper {}

fn (s Shaper) get() Shape {
	return Shape(Square{4})
}

// A sum type, then a generic struct.
pub fn shape_then_pair() Pair[int, int] {
	s := mapped[Shape, Pair[int, int]](Shaper{}, fn (sh Shape) Pair[int, int] {
		return match sh {
			Circle { Pair[int, int]{sh.r, 0} }
			Square { Pair[int, int]{sh.side, sh.side} }
		}
	})
	return s.get()
}

// A generic struct, then a sum type.
pub fn pair_then_shape() Shape {
	s := mapped[Pair[int, int], Shape](Pairs{}, fn (p Pair[int, int]) Shape {
		return Shape(Circle{p.x + p.y})
	})
	return s.get()
}

// An alias, then a generic struct.
pub fn count_then_pair() Pair[int, int] {
	s := mapped[Count, Pair[int, int]](Counter{}, fn (c Count) Pair[int, int] {
		return Pair[int, int]{int(c), int(c) + 1}
	})
	return s.get()
}

// A generic struct, then an alias.
pub fn pair_then_count() Count {
	s := mapped[Pair[int, int], Count](Pairs{}, fn (p Pair[int, int]) Count {
		return Count(p.x * p.y)
	})
	return s.get()
}

struct Doubler {}

fn (d Doubler) get() fn (int) int {
	return fn (n int) int {
		return n * 2
	}
}

// A function type, then a generic struct.
pub fn fn_then_pair() Pair[int, int] {
	s := mapped[fn (int) int, Pair[int, int]](Doubler{}, fn (f fn (int) int) Pair[int, int] {
		return Pair[int, int]{f(1), f(2)}
	})
	return s.get()
}

struct Triple {}

fn (t Triple) get() [3]int {
	return [1, 2, 3]!
}

// A fixed array, then a generic struct.
pub fn fixed_then_pair() Pair[int, int] {
	s := mapped[[3]int, Pair[int, int]](Triple{}, fn (a [3]int) Pair[int, int] {
		return Pair[int, int]{a[0], a[2]}
	})
	return s.get()
}

// A generic struct, then a fixed array.
pub fn pair_then_fixed() [3]int {
	s := mapped[Pair[int, int], [3]int](Pairs{}, fn (p Pair[int, int]) [3]int {
		return [p.x, p.y, p.x + p.y]!
	})
	return s.get()
}
