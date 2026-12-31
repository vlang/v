module field_result

pub struct Loop {
pub:
	n int
}

pub struct Prop[T] {
	read fn () T = unsafe { nil }
}

// bound stores a callback with its inferred return type.
pub fn bound[T](read fn () T) Prop[T] {
	return Prop[T]{
		read: read
	}
}

// get returns the callback result directly.
pub fn (p &Prop[T]) get() T {
	return p.read()
}

// via_local returns the callback result through an inferred local.
pub fn (p &Prop[T]) via_local() T {
	x := p.read()
	return x
}

// both returns the callback result as part of a tuple.
pub fn (p &Prop[T]) both() (T, int) {
	return p.read(), 1
}
