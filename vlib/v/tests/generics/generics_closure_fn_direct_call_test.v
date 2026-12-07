pub struct App {
}

pub fn (mut app App) register[T](service T) {
	fn [service] [T]() {
		println(service)
	}()
}

pub struct Service {
}

fn test_generics_closure_fn_direct_call() {
	mut app := App{}
	app.register(Service{})
	assert true
}

fn identity[T](value T) T {
	return value
}

fn wrap[T](value T) ?T {
	cb := fn [value] [T]() T {
		return identity[T](value)
	}
	return cb[T]()
}

fn twice[T](value T) []T {
	pair := fn [T](x T) []T {
		return [x, x]
	}
	return pair[T](value)
}

// Each instance calls its local closure, which its explicit type arguments only
// typed: a second instance used to keep `(cb[T])()` in the generated C.
fn test_closures_with_type_args_in_several_instances() {
	assert wrap[int](7) or { 0 } == 7
	assert wrap[string]('x') or { '' } == 'x'
	assert twice[int](3) == [3, 3]
	assert twice[string]('a') == ['a', 'a']
}

// The program has a function `callback` that returns `?bool`. In `wrap_with_shadowed_callback`, the local
// closure `callback`, called with explicit type arguments, shadows it.
fn callback(x int) ?bool {
	return x > 0
}

fn wrap_with_shadowed_callback[T](value T) ?T {
	callback := fn [value] [T]() T {
		return identity[T](value)
	}
	return callback[T]()
}

fn test_local_closure_called_with_type_args_shadows_a_function_of_its_name() {
	assert callback(1) or { false }
	assert wrap_with_shadowed_callback[int](7) or { 0 } == 7
}

fn foo[T]() string {
	x := fn () string {
		return 'ok'
	}
	return x()
}

fn test_generic_fn_with_anon_fn() {
	ret := foo[int]()
	assert ret == 'ok'
}

struct CapturedValue[T] {
	item T
}

fn (value CapturedValue[T]) get() !T {
	return value.item
}

fn (value CapturedValue[T]) plain() T {
	return value.item
}

fn (value &CapturedValue[T]) pointer() T {
	return value.item
}

fn read_direct_result[M](model &M) string {
	item := model.get() or { panic(err) }
	return item.str()
}

fn read_captured_result[M](model &M) string {
	read := fn [model] [M]() string {
		item := model.get() or { panic(err) }
		return item.str()
	}
	return read()
}

fn read_captured_plain[M](model &M) string {
	read := fn [model] [M]() string {
		return model.plain().str()
	}
	return read()
}

fn read_captured_pointer[M](model &M) string {
	read := fn [model] [M]() string {
		return model.pointer().str()
	}
	return read()
}

fn test_generic_receiver_arguments_come_from_the_captured_receiver() {
	integer := CapturedValue[int]{ item: 12 }
	decimal := CapturedValue[f64]{ item: 12.5 }
	text := CapturedValue[string]{ item: 'hello' }
	flag := CapturedValue[bool]{ item: true }
	assert read_captured_result(&integer) == '12'
	assert read_captured_result(&decimal) == '12.5'
	assert read_captured_result(&text) == 'hello'
	assert read_captured_result(&flag) == 'true'
	assert read_captured_plain(&integer) == '12'
	assert read_captured_plain(&decimal) == '12.5'
	assert read_captured_plain(&text) == 'hello'
	assert read_captured_plain(&flag) == 'true'
	assert read_direct_result(&integer) == '12'
	assert read_direct_result(&decimal) == '12.5'
	assert read_captured_pointer(&integer) == '12'
	assert read_captured_pointer(&text) == 'hello'
}
