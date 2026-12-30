module box

pub struct Loop {
pub:
	n int
}

pub struct Prop[T] {
	read fn () T = unsafe { nil }
}

// bound stores the callback in a property.
pub fn bound[T](read fn () T) Prop[T] {
	return Prop[T]{
		read: read
	}
}

// get returns the current value.
pub fn (p &Prop[T]) get() T {
	return p.read()
}
