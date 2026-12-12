import v.tests.testdata.generic_names

// The program's `Decoder` has generic methods named like the module's `Decoder`.
// The module's calls used to get the program's specializations.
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
	value := generic_names.decode[generic_names.Decoded]('{"a":1,"b":2}') or { panic(err) }
	assert value as map[string]int == {
		'a': 1
		'b': 2
	}
	numbers := generic_names.decode[[]int]('[1, 2]') or { panic(err) }
	assert numbers == [1, 2]
}
