module main

struct Decoder {
	json string
}

pub fn decode[T](val string) !T {
	mut decoder := Decoder{
		json: val
	}

	mut result := T{}
	decoder.decode_value(mut &result)!
	return result
}

@[unsafe]
fn (mut decoder Decoder) decode_value[T](mut val T) ! {
	$if T is $array {
		mut array_element := create_array_element(val)

		decoder.decode_value(mut array_element)!
		println(array_element)
		dump(array_element)
		assert &array_element != unsafe { nil }

		val << array_element
	} $else $if T is $map {
		mut map_value := create_map_value(val)

		decoder.decode_value(mut map_value)!
		println(map_value)
		dump(map_value)
		assert &map_value != unsafe { nil }

		val['key'] = map_value
	}
}

@[unsafe]
fn create_array_element[T](array []T) T {
	a := T{}
	dump(a)
	dump(a.str)
	assert a.str != unsafe { nil }
	return a
}

@[unsafe]
fn create_map_value[K, V](map_ map[K]V) V {
	a := V{}
	dump(a)
	dump(a.str)
	assert a.str != unsafe { nil }
	return a
}

fn test_comptime_default_collection_elements() {
	assert decode[[]string]('["1", "2", "3"]')! == ['']
	assert decode[[]int]('[1, 2, 3]')! == [0]
	assert decode[map[string]string]('{"val": "2"}')! == {
		'key': ''
	}
	assert decode[map[string]int]('{"a": 1}')! == {
		'key': 0
	}
}

// decode_indexed exercises indexing a generic array or map after inserting a default value.
pub fn decode_indexed[T](val string) !T {
	mut decoder := Decoder{
		json: val
	}

	mut result := T{}
	decoder.decode_indexed_value(mut &result)!
	return result
}

fn (mut decoder Decoder) decode_indexed_value[T](mut val T) ! {
	$if T.unaliased_typ is $array {
		mut array_element := create_indexed_array_element(val)

		decoder.decode_indexed_value(mut array_element)!

		val << array_element

		assert val.len == 1
		assert val[0] == array_element
	} $else $if T.unaliased_typ is $map {
		mut map_value := create_indexed_map_value(val)

		decoder.decode_indexed_value(mut map_value)!

		val['key'] = map_value

		assert val.len == 1
		assert val['key'] == map_value
	}
}

fn create_indexed_array_element[T](array []T) T {
	return T{}
}

fn create_indexed_map_value[K, V](map_ map[K]V) V {
	return V{}
}

fn test_comptime_indexes_default_collection_elements() {
	assert decode_indexed[[]int]('[1, 2, 3]')! == [0]
	assert decode_indexed[[]string]('["1", "2", "3"]')! == ['']
	assert decode_indexed[map[string]int]('{"a": 1}')! == {
		'key': 0
	}
	assert decode_indexed[map[string]string]('{"val": "2"}')! == {
		'key': ''
	}
}

fn t[T](a T) string {
	$if a is $map {
		mut s := ''
		s += '${typeof[T]().name}\n'
		s += '${T.key_type == typeof[u8]().idx} | ${typeof(T.key_type).name} | ${typeof[T]().key_type == typeof[u8]().idx} | ${typeof(typeof[T]().key_type).name}\n'
		s += '${T.value_type == typeof[string]().idx} | ${typeof(T.value_type).name} | ${typeof[T]().value_type == typeof[string]().idx} | ${typeof(typeof[T]().value_type).name}\n'
		s += '${T.idx == typeof[T]().idx} | ${typeof(T.idx).name} | ${typeof(typeof[T]().idx).name}'
		return s
	} $else $if a is $array {
		return '${typeof[T]().name} >> ${T.element_type == typeof[rune]().idx} | ${typeof(T.element_type).name} | ${typeof[T]().element_type == typeof[rune]().idx} | ${typeof(typeof[T]().element_type).name}'
	}
	return ''
}

fn test_comptime_collection_element_types() {
	assert t(map[u8]string{}) == 'map[u8]string\ntrue | u8 | true | u8\ntrue | string | true | string\ntrue | int | int'
	assert t([]rune{}) == '[]rune >> true | rune | true | rune'
}
