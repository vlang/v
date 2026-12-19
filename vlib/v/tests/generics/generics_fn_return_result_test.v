fn make_2x3[T](mut res [][]T) ! {
	mut a := []T{len: 6}
	res = reshape[T](a, [2, 3])!
}

fn reshape[T](y []T, dims []int) ![][]T {
	mut res := [][]T{len: dims[0], init: []T{len: 1}}
	return res
}

fn test_generic_fn_return_result() {
	mut acopy := [][]f32{len: 1, init: []f32{len: 1}}
	make_2x3(mut acopy)!
	dump(acopy)
	assert '${acopy}' == '[[0.0], [0.0]]'

	mut bcopy := [][]u8{len: 1, init: []u8{len: 1}}
	make_2x3(mut bcopy)!
	dump(bcopy)
	assert '${bcopy}' == '[[0], [0]]'
}

fn get_value[T]() ?T {
	return none
}

fn get_value_result[T]() !T {
	return error('no result')
}

fn test_generic_function_that_returns_an_option() {
	value := get_value[&int]() or { unsafe { &int(0) } }
	assert value == unsafe { nil }
	sval := get_value[string]() or { 'abc' }
	assert sval == 'abc'
	uval := get_value[u64]() or { 123 }
	assert uval == 123
}

fn test_generic_function_that_returns_an_error() {
	sval := get_value_result[string]() or { 'xyz' }
	assert sval == 'xyz'
	ival := get_value_result[int]() or { 456 }
	assert ival == 456
	pval := get_value_result[&int]() or { unsafe { &int(789) } }
	assert u64(pval) == u64(unsafe { &int(789) })
}

// For issue 27786: the temp var of an `if x := opt {` guard inside a generic
// function was declared with the option type of the last checked
// instantiation, producing invalid C code for all other instantiations.
fn unwrap_option_or[T](option_type ?T, default_value T) T {
	if some_value := option_type {
		return some_value
	}
	return default_value
}

fn unwrap_option_or_option[T](option_type ?T, default_option ?T) ?T {
	if some_value := option_type {
		return some_value
	}
	return default_option
}

fn test_if_guard_on_generic_option_param() {
	assert unwrap_option_or[string](?string('hi'), 'def') == 'hi'
	assert unwrap_option_or[string](none, 'def') == 'def'
	assert unwrap_option_or[bool](?bool(true), false) == true
	assert unwrap_option_or[i32](?i32(7), 3) == 7
	a := unwrap_option_or_option[string](none, ?string('fallback'))
	assert a? == 'fallback'
	b := unwrap_option_or_option[i32](?i32(5), none)
	assert b? == 5
}

fn generic_option_default[T]() ?T {
	mut opt := ?T{}
	return opt
}

fn test_generic_option_struct_init_preserves_option_flag() {
	assert generic_option_default[int]()? == 0
}

struct Named {
	name string
}

struct Empty {}

type Reference = Empty | Named

fn unwrap[T](value ?T) T {
	return value or { panic('none') }
}

fn name_after_guard(value ?Reference) string {
	if value == none {
		return 'none'
	}
	unwrapped := unwrap(value)
	if unwrapped is Named {
		return unwrapped.name
	}
	return 'empty'
}

fn test_guarded_optional_sumtype_is_passed_to_generic_option_parameter() {
	assert name_after_guard(Reference(Named{ name: 'value' })) == 'value'
	assert name_after_guard(Reference(Empty{})) == 'empty'
	assert name_after_guard(none) == 'none'
}

struct GenericMapIterator[T] {
mut:
	values []T
	index  int
}

fn (mut iter GenericMapIterator[T]) next() ?T {
	if iter.index >= iter.values.len {
		return none
	}
	value := iter.values[iter.index]
	iter.index++
	return value
}

fn test_generic_optional_map_return() {
	mut iter := GenericMapIterator[map[string]int]{
		values: [map[string]int{
			'one': 1
		}]
	}
	value := iter.next() or {
		assert false
		return
	}
	assert value == {
		'one': 1
	}
	assert iter.next() == none
}

fn decode_map[K, V](a map[K]V) !map[K]V {
	return a
}

fn decode[T]() !T {
	return decode_map(T{})!
}

fn test_generic_result_preserves_map_payload_type() {
	x_str_str := decode[map[string]string]() or { panic(err) }
	x_str_int := decode[map[string]int]() or { panic(err) }

	assert typeof(x_str_str).name == 'map[string]string'
	assert typeof(x_str_int).name == 'map[string]int'
}
