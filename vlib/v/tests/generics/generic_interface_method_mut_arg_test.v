// A `mut` argument passed through a method of a generic interface instance
// refers to the caller's value, as it does through a non-generic interface.
interface Sink {
mut:
	push(x int)
}

struct Recorder {
mut:
	xs []int
}

fn (mut r Recorder) push(x int) {
	r.xs << x
}

interface Gen[T] {
	draw(mut s Sink) T
}

struct PushOne {}

fn (g PushOne) draw(mut s Sink) int {
	s.push(1)
	return 0
}

fn make_gen() Gen[int] {
	return PushOne{}
}

fn test_mut_arg_through_generic_interface_method() {
	mut r := Recorder{}
	g := Gen[int](PushOne{})
	g.draw(mut r)
	g.draw(mut r)
	assert r.xs == [1, 1]
}

fn test_mut_arg_through_generic_interface_method_on_rvalue_receiver() {
	mut r := Recorder{}
	make_gen().draw(mut r)
	assert r.xs == [1]
}
