module main

struct FooParams[K, V] {
	k  K
	v  V
	k2 K
}

struct Foo[K, V] {
	k K
mut:
	m map[K]V
}

fn new_foo[K, V](params FooParams[K, V]) Foo[K, V] {
	return Foo[K, V]{
		k: params.k2
		m: {
			params.k: params.v
		}
	}
}

fn (mut p Foo[K, V]) f() {
	mut y := p.m.move()
	y.clear()
	y.reserve(6)
	y.delete(p.k)
	assert y.keys().len == 0
	assert y.values().len == 0
	assert y.clone().len == 0
	unsafe { y.free() }
}

fn test_generic_map_move_and_clear() {
	mut foo := new_foo(FooParams{ k: 'abc', v: 42, k2: 'def' })
	foo.f()
}

fn call_key_is_generic[T](v T) {
	a := map[T]u8{}
	_ := a.keys().filter(it == v)
}

fn call_value_is_generic[T](v T) {
	a := map[u8]T{}
	_ := a.values().filter(it == v)
}

fn call_all_is_generic_keys_method[T, U](v T) {
	a := map[T]U{}
	_ := a.keys().filter(it == v)
}

fn call_all_is_generic_values_method[T, U](v U) {
	a := map[T]U{}
	_ := a.values().filter(it == v)
}

fn test_call_has_generic() {
	call_key_is_generic[int](1)
	call_value_is_generic[string]('')
	call_all_is_generic_keys_method[int, string](1)
	call_all_is_generic_values_method[int, string]('')
	assert true
}
