module generic_struct_field_module_types

pub struct Pair[A, B] {
pub:
	a A
	b B
}

pub enum Mode {
	off
	on = 4
}

pub struct Item {
pub:
	n int
}

pub struct G[T] {
pub:
	p Pair[T, map[Mode]T]
	q Pair[T, fn (Item) T]
}

// call_q invokes the callback stored in the generic struct's function field.
pub fn call_q[T](g G[T]) T {
	return g.q.b(Item{ n: 1 })
}
