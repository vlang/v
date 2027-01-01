fn async_map[T](arr []T, func fn (T) T) []T {
	mut threads := []thread T{}
	for element in arr {
		threads << spawn func(element)
	}
	return threads.wait()
}

fn test_generic_array_of_threads() {
	arr1 := [1, 2, 3, 4]
	results1 := async_map(arr1, fn (a int) int {
		return -a
	})
	println(results1)
	assert results1 == [-1, -2, -3, -4]

	arr2 := [1.0, 2.0, 3.0, 4.0]
	results2 := async_map(arr2, fn (a f64) f64 {
		return -a
	})
	println(results2)
	assert results2 == [-1.0, -2.0, -3.0, -4.0]
}

// Regression test, sibling of https://github.com/vlang/v/issues/30842
//
// A generic fn with a `thread T` parameter, called without explicit type
// arguments, was rejected by the checker (`cannot use thread string as
// thread T`): `T` was not inferred from the thread handle's payload type,
// and the transformer/cgen unifiers had no `thread` arm either.

struct Msg {
	text string
}

fn wait_it[T](t thread T) T {
	return t.wait()
}

fn payload_default[T](_t thread T) T {
	return T{}
}

fn work_string() string {
	return 'w'
}

fn work_int(n int) int {
	return n * 2
}

fn work_msg(text string) Msg {
	return Msg{
		text: text
	}
}

fn test_implicit_thread_string() {
	t := spawn work_string()
	assert wait_it(t) == 'w'
}

fn test_implicit_thread_int() {
	t := spawn work_int(21)
	assert wait_it(t) == 42
	assert payload_default(spawn work_int(1)) == 0
}

fn test_implicit_thread_struct_payload() {
	t := spawn work_msg('hello')
	m := wait_it(t)
	assert m.text == 'hello'
	assert payload_default(spawn work_msg('x')).text == ''
}

fn test_explicit_thread_still_works() {
	t := spawn work_string()
	assert wait_it[string](t) == 'w'
}

// Regression test for https://github.com/vlang/v/issues/39222
// `spawn` of an implicit generic call used to pass the open declared return
// type (`T`, `[]T`) to the enclosing generic call instead of the specialized
// return type from the spawned call's own arguments.

fn double_generic[T](x T) T {
	return x + x
}

fn twice_generic[T](x T) []T {
	return [x, x]
}

fn wait_thread[T](t thread T) T {
	return t.wait()
}

fn test_spawn_implicit_generic_thread_payload() {
	assert wait_thread(spawn double_generic('a')) == 'aa'
	assert wait_thread(spawn double_generic(2)) == 4
}

fn test_spawn_implicit_generic_thread_array_payload() {
	assert wait_thread(spawn twice_generic(5)) == [5, 5]
	assert wait_thread(spawn twice_generic('a')) == ['a', 'a']
}
