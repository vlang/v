struct Outer[T] {
mut:
	inner Inner[T]
}

struct Inner[T] {
	val T
}

fn (mut i Inner[T]) next[S](input S) f64 {
	$if S is f32 {
		return 32
	} $else {
		panic('"${S.name}" is not supported')
		return 0
	}
}

fn (mut o Outer[T]) next[S](input S) f64 {
	$if S is f32 {
		return o.inner.next(input)
	} $else {
		panic('"${S.name}" is not supported')
		return 0
	}
}

fn test_generics_method_on_nested_struct() {
	mut outer := Outer[f64]{
		inner: Inner[f64]{
			val: 1.1
		}
	}
	r1 := outer.inner.next[f32](99.0)
	println(r1)
	assert r1 == 32.0

	r2 := outer.inner.next[f64, f32](99.0)
	println(r2)
	assert r2 == 32.0

	r3 := outer.inner.next(f32(99.0))
	println(r3)
	assert r3 == 32.0
}

fn test_generics_forward_method_to_nested_struct() {
	mut outer := Outer[f64]{
		inner: Inner[f64]{
			val: 1.1
		}
	}

	res := outer.next(f32(99.0))
	println(res)
	assert res == 32.0
}

enum NestedMethodEvent {
	first
}

struct NestedMethodTarget[T] {
mut:
	values []T
}

fn (mut target NestedMethodTarget[T]) add(value T) {
	target.values << value
}

fn (target &NestedMethodTarget[T]) count() int {
	return target.values.len
}

struct NestedMethodOwner[T] {
mut:
	target &NestedMethodTarget[T]
}

fn new_nested_method_owner[T]() &NestedMethodOwner[T] {
	return &NestedMethodOwner[T]{
		target: &NestedMethodTarget[T]{}
	}
}

fn test_generic_method_on_nested_field() {
	mut string_owner := new_nested_method_owner[string]()
	string_owner.target.add('value')
	assert string_owner.target.count() == 1

	mut int_owner := new_nested_method_owner[int]()
	int_owner.target.add(1)
	assert int_owner.target.count() == 1

	mut enum_owner := new_nested_method_owner[NestedMethodEvent]()
	enum_owner.target.add(.first)
	assert enum_owner.target.count() == 1
}
