module box

pub struct Loop {
pub:
	n int
}

pub struct Prop[T] {
	read fn () T = unsafe { nil }
}

pub fn bound[T](read fn () T) Prop[T] {
	return Prop[T]{
		read: read
	}
}

pub fn (p &Prop[T]) get() T {
	return p.read()
}

pub fn (p &Prop[T]) both() (T, int) {
	return p.read(), 1
}
