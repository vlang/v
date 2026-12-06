import json2

// The program's `Decoder` has generic methods named like those of json2's `Decoder`;
// json2's own calls of them used to get the program's specializations.
struct User {
	name string
}

type Users = map[string]User

struct Decoder {}

fn (mut decoder Decoder) decode_map[K, V](mut val map[K]V) {
	val[K{}] = V{}
}

fn (mut decoder Decoder) decode_value[T](mut val T) {
	$if T.unaliased_typ is $map {
		decoder.decode_map(mut val)
	}
}

fn decode[T]() T {
	mut decoder := Decoder{}
	mut result := T{}
	decoder.decode_value(mut result)
	return result
}

fn test_generic_method_of_main_type_named_like_module_type() {
	users := decode[Users]()
	assert users.len == 1
	value := json2.decode[json2.Any]('{"a":"a","b":1}') or { panic(err) }
	assert value.str() == '{"a":"a","b":1}'
	numbers := json2.decode[[]int]('[1, 2]') or { panic(err) }
	assert numbers == [1, 2]
}
