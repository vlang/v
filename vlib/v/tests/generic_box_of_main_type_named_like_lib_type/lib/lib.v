module lib

pub struct Ban {
pub:
	reason string
}

pub interface Invoker {
	invoke() string
}

pub struct Bound[T] {
pub:
	proto T
}

pub fn (b Bound[T]) invoke() string {
	return 'invoked'
}

pub struct Registry {
pub mut:
	all []Invoker
}

pub fn (mut r Registry) add[T](proto T) {
	r.all << Invoker(Bound[T]{
		proto: proto
	})
}
