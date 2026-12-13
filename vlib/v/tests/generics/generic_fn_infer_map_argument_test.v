import maps

fn f[T](src map[string]T) T {
	return src['a']
}

fn test_generic_fn_infer_map_arg() {
	r1 := f({
		'a': 1
	})
	println(r1)
	assert r1 == 1

	r2 := f({
		'a': 'hello'
	})
	println(r2)
	assert r2 == 'hello'
}

fn print_map[K, V](x map[K]V) string {
	println(x)
	return '${x}'
}

fn test_generics_infer_map_type() {
	m1 := {
		'one': 1
	}
	assert print_map(m1) == "{'one': 1}"

	m2 := {
		'one': 1.1
	}
	assert print_map(m2) == "{'one': 1.1}"

	m3 := {
		'one': 'a'
	}
	assert print_map(m3) == "{'one': 'a'}"

	m4 := {
		1: 'one'
	}
	assert print_map(m4) == "{1: 'one'}"

	m5 := {
		1.1: 'one'
	}
	assert print_map(m5) == "{1.1: 'one'}"

	m6 := {
		'a': 'one'
	}
	assert print_map(m6) == "{'a': 'one'}"
}

fn get_element[T](arr [3]T) string {
	return '${arr[1]}'
}

fn test_generic_fn_infer_fixed_array() {
	a := [1, 2, 3]!
	mut ret := get_element(a)
	println(ret)
	assert ret == '2'

	b := ['a', 'b', 'c']!
	ret = get_element(b)
	println(ret)
	assert ret == 'b'

	c := [1.1, 2.2, 3.3]!
	ret = get_element(c)
	println(ret)
	assert ret == '2.2'

	d := [`a`, `b`, `c`]!
	ret = get_element(d)
	println(ret)
	assert ret == 'b'

	e := [true, false, true]!
	ret = get_element(e)
	println(ret)
	assert ret == 'false'
}

fn function_that_receives_an_array_of_generic_type[T](array []T) {
	assert array.len == 0
}

fn function_that_returns_an_array_of_generic_type[T]() []T {
	return []
}

fn func[T]() {
	res := function_that_returns_an_array_of_generic_type[T]()
	function_that_receives_an_array_of_generic_type(res)
	assert res.len == 0
	function_that_receives_an_array_of_generic_type[T](res)
}

fn test_generic_fn_infers_element_type_from_array_local() {
	func[string]()
	func[int]()
	func[f64]()
}

fn reduce_slices[T](items []T, combine fn (T, T) T) T {
	mut result := items[0]
	for item in items[1..] {
		result = combine(result, item)
	}
	return result
}

fn test_generic_array_literal_infers_slice_elements() {
	data := [u8(1), 2, 3, 4]
	middle := data[1..3]
	result := reduce_slices([data[..1], middle, data[3..]], fn (acc []u8, item []u8) []u8 {
		mut combined := acc.clone()
		combined << item
		return combined
	})
	assert result == data
}

fn unmarshal_any[T]() T {
	mut typ := T{}
	$if T is $array {
		unmarshal_array(mut typ)
	}
	return typ
}

fn unmarshal_array[T](mut typ []T) {
	typ << 42
}

fn test_infer_generic_array_type_in_nested_call() {
	ret := unmarshal_any[[]int]()
	println(ret)
	assert ret == [42]
}

fn generic[T](items ...T) string {
	return '${items}'
}

fn test_generic_fn_infer_variadic() {
	ret1 := generic([1, 2, 3], [4, 5, 6])
	println(ret1)
	assert ret1 == '[[1, 2, 3], [4, 5, 6]]'

	ret2 := generic(['a', 'b'], ['c', 'd'])
	println(ret2)
	assert ret2 == "[['a', 'b'], ['c', 'd']]"

	ret3 := generic(1.1, 2.2, 3.3)
	println(ret3)
	assert ret3 == '[1.1, 2.2, 3.3]'
}

fn check_map_keys_and_values[T](a T) {
	assert a.keys() == ['aa', 'bb']
	assert a.values() == [11, 22]
}

fn test_generic_fn_call_map_keys_values() {
	a := {
		'aa': 11
		'bb': 22
	}
	check_map_keys_and_values(a)
}

fn check_generic_map_cast[A](a A) {
	expect_map_2_args(a, 1)
	print_inferred_map(A(a))
}

fn print_inferred_map[K, V](a map[K]V) {
	println(a)
}

fn expect_map_2_args[K, V](a map[K]V, b int) {
	assert b == 1
	println(b)
}

fn test_generic_map_inference_through_cast() {
	a := {
		'a': 1
	}
	b := {
		1: 'a'
	}
	check_generic_map_cast(a)
	check_generic_map_cast(b)
	assert true
}

fn generic1[K, V](a map[K]V) string {
	t := expect_map[K, V](a)
	dump(t)
	return '${t}'
}

fn generic2[K, V](a map[K]V) string {
	t := expect_map(a)
	dump(t)
	return '${t}'
}

fn expect_map[K, V](a map[K]V) map[K]V {
	return a
}

fn test_generics_with_generics_fn_return_map_type() {
	a := {
		'a': 1
	}
	b := {
		1: 'a'
	}
	assert generic1(a) == "{'a': 1}"
	assert generic1(b) == "{1: 'a'}"
	assert generic2(a) == "{'a': 1}"
	assert generic2(b) == "{1: 'a'}"
}

fn counts[T](variables []T) map[T]int {
	mut tally := map[T]int{}
	for var in variables {
		tally[var]++
	}
	return tally
}

fn str_fn() {
	a2 := ['1', '2', '3', '4', '5', '3', '1']
	ret := counts(a2)
	println(ret)
	assert ret.len == 5
}

fn int_fn() {
	a1 := [1, 2, 3, 4, 5, 2, 3]
	ret := counts(a1)
	println(ret)
	assert ret.len == 5
}

fn float_fn() {
	a3 := [0.1, 0.02, 0.3, 4.0, 0.3]
	ret := counts(a3)
	println(ret)
	assert ret.len == 4
}

fn test_generic_map_with_generic_type_key() {
	str_fn()
	float_fn()
	int_fn()
}

interface MappedValue {
	text() string
}

struct MapItem {
	value string
}

fn (item MapItem) text() string {
	return item.value
}

fn map_item_text(key string, value MappedValue) (string, string) {
	return key, value.text()
}

fn keep_map_item(key string, value MappedValue) (string, MappedValue) {
	return key, value
}

fn consume_string_map(input map[string]string) string {
	return input['key']
}

fn consume_interface_map(input map[string]MappedValue) string {
	return input['key'].text()
}

fn test_generic_interface_map_callback_inference() {
	mut input := map[string]MappedValue{}
	input['key'] = MapItem{ value: 'value' }
	assert consume_string_map(maps.to_map(input, map_item_text)) == 'value'
	result := maps.to_map(input, map_item_text)
	assert typeof(result).name == 'map[string]string'
	assert result['key'] == 'value'
	assert consume_interface_map(maps.to_map(input, keep_map_item)) == 'value'
}
