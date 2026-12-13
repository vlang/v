type I64 = i64

fn test[T](a ?T) ?T {
	w := ?T(a)
	return w
}

fn test_generic_option_alias() {
	a := ?i64(123)
	b := test[I64](a)
	println(b)
	assert b != none
	assert b? == 123
	c := test[I64](none)
	println(c)
	assert c == none
}

fn unwrap[T](val ?T) T {
	if u_val := val {
		return u_val
	}

	return T{}
}

fn test_option_generic_function_call_can_infer_type_implicitly() {
	toto := ?int(1)
	implicit := unwrap(toto)
	explicit := unwrap[int](toto)

	assert implicit == 1
	assert explicit == 1
}

pub type MyFn[T] = fn (mut my_state T)

fn higher_order_fn[T](initial_state T, maybe_callback ?MyFn[T]) State {
	mut my_state := initial_state
	if callback := maybe_callback {
		callback[T](mut my_state)
		callback[T](mut my_state)
	}
	return my_state
}

pub struct State {
mut:
	x int
}

fn handler(mut my_state State) {
	my_state.x += 1
}

fn test_generic_optional_callback() {
	mut state := State{}
	state = higher_order_fn[State](state, ?MyFn[State](handler))
	state = higher_order_fn[State](state, ?MyFn[State](none))
	state = higher_order_fn[State](state, handler)
	assert state.x == 4
}

struct Undefined {}

type Foo[T] = ?T | Undefined

@[params]
struct Bar {
	x Foo[bool] = Undefined{}
}

fn f(b Bar) Bar {
	return dump(b)
}

fn test_generic_sumtype_default_argument() {
	a := f()
	assert a == Bar{}
}
