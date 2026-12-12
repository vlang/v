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

// A `mut` parameter whose type is the interface's own `T`.
interface Filler[T] {
	fill(mut value T)
}

struct RecorderFill {}

fn (f RecorderFill) fill(mut value Recorder) {
	value.xs << 7
}

struct ArrayFill {}

fn (f ArrayFill) fill(mut value []int) {
	value << 5
}

fn make_recorder_filler() Filler[Recorder] {
	return RecorderFill{}
}

fn make_array_filler() Filler[[]int] {
	return ArrayFill{}
}

fn test_mut_generic_param_through_generic_interface_method() {
	mut r := Recorder{}
	f := Filler[Recorder](RecorderFill{})
	f.fill(mut r)
	f.fill(mut r)
	assert r.xs == [7, 7]
	mut xs := [1]
	g := Filler[[]int](ArrayFill{})
	g.fill(mut xs)
	assert xs == [1, 5]
}

fn test_mut_generic_param_through_generic_interface_method_on_rvalue_receiver() {
	mut r := Recorder{}
	make_recorder_filler().fill(mut r)
	assert r.xs == [7]
	mut xs := [1]
	make_array_filler().fill(mut xs)
	assert xs == [1, 5]
}

// A `mut` interface parameter whose type depends on `T`: the argument is boxed
// into the specialized interface (`TSink[int]`, `TSink[string]`) by reference.
interface TSink[T] {
mut:
	push(x T)
}

struct TRecorder[T] {
mut:
	xs []T
}

fn (mut r TRecorder[T]) push(x T) {
	r.xs << x
}

interface TGen[T] {
	draw(mut s TSink[T]) T
}

struct PushSeven {}

fn (g PushSeven) draw(mut s TSink[int]) int {
	s.push(7)
	return 7
}

struct PushHi {}

fn (g PushHi) draw(mut s TSink[string]) string {
	s.push('hi')
	return 'hi'
}

fn make_tgen() TGen[int] {
	return PushSeven{}
}

fn test_mut_generic_interface_param_through_generic_interface_method() {
	mut r := TRecorder[int]{}
	g := TGen[int](PushSeven{})
	g.draw(mut r)
	g.draw(mut r)
	assert r.xs == [7, 7]
	mut rs := TRecorder[string]{}
	h := TGen[string](PushHi{})
	h.draw(mut rs)
	assert rs.xs == ['hi']
}

fn test_mut_generic_interface_param_through_generic_interface_method_on_rvalue_receiver() {
	mut r := TRecorder[int]{}
	make_tgen().draw(mut r)
	assert r.xs == [7]
}
