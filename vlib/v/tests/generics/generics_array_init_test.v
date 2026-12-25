fn get_arr_v1[N, T](num N, val T) []T {
	return []T{len: num, init: val}
}

fn get_arr_v2[N, T](num N, val T) []T {
	return []T{len: int(num), init: val}
}

fn get_arr_v3[N, T](num N, val T) []T {
	tmp := num
	return []T{len: tmp, init: val}
}

fn get_arr_v4[N, T](num N, val T) []T {
	tmp := num + 0
	return []T{len: tmp, init: val}
}

fn get_arr_v5[N, T](num N, val T) []T {
	tmp := 0 + num
	return []T{len: tmp, init: val}
}

fn test_generic_array_init() {
	println(get_arr_v1(2, 'hallo v1'))
	a1 := get_arr_v1(2, 'hallo v1')
	assert a1 == ['hallo v1', 'hallo v1']

	println(get_arr_v2(2, 'hallo v2'))
	a2 := get_arr_v2(2, 'hallo v2')
	assert a2 == ['hallo v2', 'hallo v2']

	println(get_arr_v3(2, 'hallo v3'))
	a3 := get_arr_v3(2, 'hallo v3')
	assert a3 == ['hallo v3', 'hallo v3']

	println(get_arr_v4(2, 'hallo v4'))
	a4 := get_arr_v4(2, 'hallo v4')
	assert a4 == ['hallo v4', 'hallo v4']

	println(get_arr_v5(2, 'hallo v5'))
	a5 := get_arr_v5(2, 'hallo v5')
	assert a5 == ['hallo v5', 'hallo v5']
}

fn decode[T]() {
	a := T{123}
	b := T{u8(123)}
	assert a == b
}

fn test_generic_array_literals_convert_elements() {
	decode[[]u8]()
}

fn empty_list_of[T](_ T) []T {
	return []T{}
}

fn list_of[T](_ T) []T {
	return []T{len: 2}
}

fn fixed_of[T](_ T) [3]T {
	return [3]T{}
}

// `[]T{}` stays a dynamic array when `T` is a fixed array.
fn test_dynamic_array_init_with_fixed_array_element_type() {
	empty := empty_list_of([7]u8{})
	assert empty.len == 0
	list := list_of([4]int{})
	assert list.len == 2
	assert list[1].len == 4
	fixed := fixed_of([2]u8{})
	assert fixed.len == 3
	assert fixed[0].len == 2
}

fn func[I]() I {
	return I{0}
}

fn test_generic_init_literal_for_scalar_types() {
	assert func[f64]() == 0.0
	assert func[int]() == 0
	assert func[bool]() == false
}

fn count_str(array []string) int {
	return array.len
}

fn count_int(array []int) int {
	return array.len
}

fn count[T](array []T) int {
	return array.len
}

fn test_generics_with_empty_array_arg() {
	assert count_str(['one', 'two']) == 2
	assert count_str([]string{}) == 0
	assert count_str([]) == 0

	assert count_int([1, 2]) == 2
	assert count_int([]int{}) == 0
	assert count_int([]) == 0

	assert count[f64]([1.0, 2.0]) == 2
	assert count[f64]([]f64{}) == 0
	assert count[f64]([]) == 0

	assert count[int]([1, 2]) == 2
	assert count[int]([]int{}) == 0
	assert count[int]([]) == 0
}

fn init_scalar[T]() T {
	return T{3}
}

fn init_pair[T]() T {
	return T{3, 5}
}

fn test_generic_positional_init() {
	assert init_scalar[int]() == 3
	assert init_scalar[f64]() == 3.0
	assert init_pair[[2]int]() == [3, 5]!
	assert init_pair[[]int]() == [3, 5]
}
