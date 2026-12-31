// The result type of a generic method or function call is the open `T` of its
// declaration until the call is rewritten to its specialization. What is built
// on top of the call has to use the concrete type.
struct Box[T] {
	val T
}

fn (b Box[T]) get() T {
	return b.val
}

fn (b Box[T]) self() Box[T] {
	return b
}

fn (b &Box[T]) ref() &Box[T] {
	return b
}

fn (b Box[T]) opt() ?T {
	return b.val
}

fn (b Box[T]) res() !T {
	return b.val
}

fn show[T](v T) string {
	return '${typeof(v).name} ${v}'
}

fn id[T](v T) T {
	return v
}

fn doubled[T](b Box[T]) string {
	return show(b.get() * 2)
}

fn test_infix_of_a_generic_call_and_an_int_literal() {
	price := Box[f64]{0.25}
	assert show(price.get() * 2) == 'f64 0.5'
	assert show(2 * price.get()) == 'f64 0.5'
	assert show((price.get()) * 2) == 'f64 0.5'
	assert show(id(0.25) * 2) == 'f64 0.5'
	assert show(id(f32(0.25)) * 2) == 'f32 0.5'
	assert show(Box[i64]{5000000000}.get() + 1) == 'i64 5000000001'
	assert show(Box[u8]{3}.get() + 1) == 'u8 4'
}

fn test_infix_of_an_unwrapped_generic_call() {
	price := Box[f64]{0.25}
	assert show((price.opt() or { 1.0 }) * 2) == 'f64 0.5'
	assert show((price.res() or { 1.0 }) * 2) == 'f64 0.5'
}

fn test_infix_of_what_is_read_from_a_generic_call() {
	price := &Box[f64]{0.25}
	assert show(price.self().val * 2) == 'f64 0.5'
	assert show(2 * price.self().val) == 'f64 0.5'
	assert show(price.ref().val * 2) == 'f64 0.5'
	assert show(Box[[]f64]{[0.25]}.get()[0] * 2) == 'f64 0.5'
	c := Box[[]int]{[1, 2]}
	assert c.self().val.map(if it == 2 { 'two' } else { 'other' }) == ['other', 'two']
}

fn test_infix_of_a_generic_call_inside_a_generic_fn() {
	assert doubled(Box[f64]{0.25}) == 'f64 0.5'
	assert doubled(Box[int]{3}) == 'int 6'
}

fn test_container_methods_on_a_generic_call() {
	c := Box[[]int]{[1, 2]}
	assert c.get().map(if it == 2 { 'two' } else { 'other' }) == ['other', 'two']
	assert c.get().map(match it {
		2 { 'two' }
		else { 'other' }
	}) == ['other', 'two']
	assert c.get().filter(if it == 2 { true } else { false }) == [2]
}
