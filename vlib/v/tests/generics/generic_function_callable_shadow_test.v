import v.tests.testdata.generic_names

fn decode_shadow[T](value &T) T {
	return *value
}

fn apply_shadow[E, K](decode_shadow fn (E) K, value E) K {
	return decode_shadow(value)
}

fn apply_local_shadow[E, K](callback fn (E) K, value E) K {
	decode_shadow := callback
	return decode_shadow(value)
}

fn apply_closure_shadow[E, K](decode_shadow fn (E) K, value E) K {
	callback := fn [decode_shadow] [E, K](item E) K {
		return decode_shadow(item)
	}
	return callback(value)
}

fn apply_block_shadow[T](value T, callback fn (T) T, use_callback bool) T {
	mut result := value
	if use_callback {
		decode_shadow := callback
		result = decode_shadow(result)
	}
	return decode_shadow(&result)
}

fn apply_nested_shadow[T](value T, callback fn (T) T) T {
	return apply_block_shadow(value, callback, true)
}

fn test_generic_function_callable_parameter_shadows_function() {
	assert apply_shadow[int, string](fn (value int) string {
		return 's${value}'
	}, 1) == 's1'
	assert apply_shadow[string, int](fn (value string) int {
		return value.len
	}, 'hello') == 5
}

fn test_generic_function_local_callable_shadows_function() {
	assert apply_local_shadow[int, string](fn (value int) string {
		return 'local:${value}'
	}, 2) == 'local:2'
}

fn test_generic_function_captured_callable_shadows_function() {
	assert apply_closure_shadow[int, string](fn (value int) string {
		return 'closure:${value}'
	}, 3) == 'closure:3'
}

fn test_generic_function_unshadowed_call_remains_supported() {
	value := 4
	assert decode_shadow(&value) == 4
}

fn test_generic_function_block_shadow_ends_before_nested_generic_call() {
	assert apply_nested_shadow(4, fn (value int) int {
		return value + 1
	}) == 5
	assert apply_nested_shadow('hello', fn (value string) string {
		return value.to_upper()
	}) == 'HELLO'
	assert apply_block_shadow(4, fn (value int) int {
		return value + 1
	}, false) == 4
}

fn test_generic_function_fixed_array_local_callable_shadows_function() {
	assert apply_local_shadow[[2]int, string](fn (values [2]int) string {
		return '${values[0]}:${values[1]}'
	}, [4, 5]!) == '4:5'
}

fn test_generic_function_fixed_array_block_shadow_ends_before_nested_generic_call() {
	assert apply_nested_shadow([4, 5]!, fn (values [2]int) [2]int {
		return [values[0] + 1, values[1] + 2]!
	}) == [5, 7]!
}

struct CallableShadowBox[T] {
	value T
}

fn (b CallableShadowBox[T]) show(show fn (T) string) string {
	return show(b.value)
}

fn (b CallableShadowBox[T]) local(callback fn (T) string) string {
	show := callback
	return show(b.value)
}

fn (b CallableShadowBox[T]) describe(value T) string {
	return 'method:${value}'
}

fn (b CallableShadowBox[T]) implicit() string {
	return describe(b.value)
}

fn show_shadow_int(value int) string {
	return 'int:${value}'
}

fn test_generic_method_callable_parameter_shadows_method() {
	box := CallableShadowBox[int]{ value: 4 }
	assert box.show(show_shadow_int) == 'int:4'
	assert box.show(fn (value int) string {
		return 'closure:${value}'
	}) == 'closure:4'
	text := CallableShadowBox[string]{ value: 'hello' }
	assert text.show(fn (value string) string {
		return value.to_upper()
	}) == 'HELLO'
}

fn test_generic_method_local_callable_shadows_method() {
	box := CallableShadowBox[int]{ value: 7 }
	assert box.local(show_shadow_int) == 'int:7'
}

fn test_generic_method_implicit_receiver_call_remains_supported() {
	box := CallableShadowBox[int]{ value: 9 }
	assert box.implicit() == 'method:9'
}

// The program has a function `callback` that returns `?bool`. In the generic
// functions, `callback` is a parameter, and `.map(callback(it))` maps to its result.
fn callback(x int) ?bool {
	return x > 0
}

struct Tensor[T] {
	data []T
}

fn (t &Tensor[T]) apply[T](callback fn (T) T) []T {
	return t.data.map(callback(it))
}

fn apply_plain[T](data []T, callback fn (T) T) []T {
	return data.map(callback(it))
}

fn test_map_of_a_callback_parameter_named_like_a_function() {
	assert callback(1) or { false }
	t := &Tensor[f64]{
		data: [f64(1)]
	}
	assert t.apply(fn (v f64) f64 {
		return v + 1
	}) == [f64(2)]
	assert apply_plain([1, 2], fn (v int) int {
		return v * 2
	}) == [2, 4]
}

struct User {
	name string
}

// names_and_shouted has a local function and a lambda that both name their
// parameter `x`: in each instance, each one keeps its own `x`.
fn names_and_shouted[T](xs []T) ([]int, []string) {
	count := fn (x T) int {
		return x.name.len
	}
	lengths := xs.map(count)
	return lengths, xs.map(|x| x.name.to_upper())
}

fn shouted[T](xs []T) []string {
	count := fn (x T) int {
		return x.name.len
	}
	assert xs.map(count).len == xs.len
	return xs.map(|x| x.name.to_upper())
}

fn test_a_lambda_keeps_its_parameter_after_a_local_function_with_the_same_one() {
	users := [User{'ana'}, User{'bob'}]
	assert shouted(users) == ['ANA', 'BOB']
	lengths, names := names_and_shouted(users)
	assert lengths == [3, 3]
	assert names == ['ANA', 'BOB']
}

struct ShadowUser {
	name string
}

type ShadowCallback = fn (int) int

fn initial(value int) int {
	return value + 1
}

fn duplicate_initial[T](initial T) T {
	mut element := initial
	return element
}

fn test_generic_value_parameter_shadows_function() {
	assert duplicate_initial(7) == 7
	assert duplicate_initial('value') == 'value'
	assert duplicate_initial(true)
	assert duplicate_initial(ShadowUser{ name: 'Ada' }).name == 'Ada'
	assert duplicate_initial([4, 5]!) == [4, 5]!
}

fn test_generic_callback_parameter_keeps_its_own_signature() {
	callback := duplicate_initial(fn (value string) string {
		return value.to_upper()
	})
	assert callback('ada') == 'ADA'
	alias := duplicate_initial(ShadowCallback(initial))
	assert alias(5) == 6
	callbacks := [initial]
	assert callbacks[0](5) == 6
}

fn test_imported_generic_parameter_shadows_main_function() {
	users := generic_names.decode_elements[ShadowUser]([ShadowUser{'Ada'}]) or { panic(err) }
	assert users.len == 1
	assert users[0].name == 'Ada'
	values := generic_names.decode_elements[int]([0, 1]) or { panic(err) }
	assert values == [2, 3]
}
