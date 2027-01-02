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

// Inside a generic function the argument of the spawned call is an open `T`.
fn double_in_thread[T](x T) T {
	return wait_thread(spawn double_generic(x))
}

fn double_local_in_thread[T](x T) T {
	y := x
	return wait_thread(spawn double_generic(y))
}

fn double_if[T](x T, cond bool) T {
	return if cond { wait_thread(spawn double_generic(x)) } else { x }
}

fn twice_in_thread[T](x T) []T {
	return wait_thread_array(spawn twice_generic(x))
}

fn double_both[T](x T) []T {
	return wait_thread_handles([spawn double_generic(x), spawn double_generic(x)])
}

fn wait_thread_handles[T](ts []thread T) []T {
	return ts.wait()
}

fn wait_thread_array[T](t thread []T) []T {
	return t.wait()
}

struct ThreadBox[T] {
	v T
}

fn (b ThreadBox[T]) doubled() T {
	return wait_thread(spawn double_generic(b.v))
}

fn test_spawn_implicit_generic_inside_generic_function() {
	assert double_in_thread('a') == 'aa'
	assert double_in_thread(3) == 6
	assert double_in_thread(1.5) == 3.0
	assert double_local_in_thread('a') == 'aa'
	assert double_local_in_thread(3) == 6
	assert double_if('a', true) == 'aa'
	assert double_if(3, true) == 6
	assert double_if(3, false) == 3
	assert twice_in_thread('a') == ['a', 'a']
	assert twice_in_thread(3) == [3, 3]
	assert double_both('a') == ['aa', 'aa']
	assert double_both(3) == [6, 6]
	assert ThreadBox[string]{'a'}.doubled() == 'aa'
	assert ThreadBox[int]{3}.doubled() == 6
}

fn maybe_generic[T](x T) ?T {
	return x
}

fn result_generic[T](x T) !T {
	return x
}

fn maybe_string(x string) ?string {
	return x
}

fn result_int(x int) !int {
	return x
}

fn maybe_int_map(x int) ?map[string]int {
	return {
		'a': x
	}
}

fn wait_option[T](t thread ?T) ?T {
	return t.wait()
}

fn wait_result[T](t thread !T) !T {
	return t.wait()
}

fn wait_option_map[T](t thread ?map[string]T) T {
	m := t.wait() or { panic('none') }
	return m['a']
}

fn maybe_in_thread[T](x T) ?T {
	return wait_option(spawn maybe_generic(x))
}

fn result_in_thread[T](x T) !T {
	return wait_result(spawn result_generic(x))
}

struct OptionThread[T] {
	t thread ?T
}

fn test_option_and_result_thread_payload() {
	assert wait_option(spawn maybe_generic('a'))? == 'a'
	assert wait_option(spawn maybe_generic[int](2))? == 2
	assert wait_result(spawn result_generic(5))! == 5
	assert wait_option(spawn maybe_string('b'))? == 'b'
	assert wait_result(spawn result_int(6))! == 6
	t := spawn maybe_string('c')
	assert wait_option(t)? == 'c'
	assert wait_option_map(spawn maybe_int_map(7)) == 7
	assert maybe_in_thread('d')? == 'd'
	assert maybe_in_thread(8)? == 8
	assert result_in_thread('e')! == 'e'
	assert result_in_thread(9)! == 9
	handle := OptionThread[string]{
		t: spawn maybe_string('f')
	}
	value := handle.t.wait()?
	assert value == 'f'
}

fn test_spawn_implicit_generic_in_array_method_callback() {
	assert [1, 2].map(wait_thread(spawn double_generic(it))) == [2, 4]
	assert ['a', 'b'].map(wait_thread(spawn double_generic(it))) == ['aa', 'bb']
	assert [1, 2, 3].filter(wait_thread(spawn double_generic(it)) > 2) == [2, 3]
	assert [1, 2].map(|x| wait_thread(spawn double_generic(x))) == [2, 4]
}

fn double_handles[T](x T) []T {
	a := [spawn double_generic(x)].wait()
	t := spawn twice_generic(x)
	return [a[0], t.wait()[0]]
}

fn test_spawn_implicit_generic_handle_without_checked_call() {
	both := [spawn double_generic('a'), spawn double_generic('b')].wait()
	assert both == ['aa', 'bb']
	passed := wait_thread_handles([spawn double_generic(1), spawn double_generic(2)])
	assert passed == [2, 4]
	single := (spawn double_generic(3)).wait()
	assert single == 6
	assert typeof(spawn double_generic('x')).name == 'thread string'
	threads := [spawn twice_generic(3)]
	lists := threads.wait()
	assert lists == [[3, 3]]
	assert double_handles('a') == ['aa', 'a']
	assert double_handles(3) == [6, 3]
}
