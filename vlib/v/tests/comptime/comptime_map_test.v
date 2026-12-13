import v.tests.testdata.option_inputs

struct StructType {
mut:
	val string = 'string from StructType'
}

struct Data {
mut:
	not_map       string
	empty_to_test map[string]string
	users         map[string]StructType
	extra         map[string]map[string]int
}

fn test_comptimeselector_map_different_types() {
	data := Data{
		users: {
			'a': StructType{}
		}
		extra: {
			'b': {
				'c': 10
			}
		}
	}

	mut keys := []string{}
	mut vals := []string{}

	$for field in Data.fields {
		$if field.typ is $map {
			for k, v in data.$(field.name) {
				keys << k.str()
				vals << v.str()
			}
		}
	}
	assert keys == ['a', 'b']
	assert vals[0] == "StructType{
    val: 'string from StructType'
}"
	assert vals[1] == "{'c': 10}"
}

fn test_comptime_var_map_different_types() {
	data := Data{
		users: {
			'a': StructType{}
		}
		extra: {
			'b': {
				'c': 10
			}
		}
	}

	mut keys := []string{}
	mut vals := []string{}

	$for field in Data.fields {
		$if field.typ is map[string]StructType {
			gg := data.$(field.name).clone()
			for k, v in gg {
				keys << k.str()
				vals << v.str()
			}
		} $else $if field.typ is map[string]map[string]int {
			gg := data.$(field.name).clone()
			for k, v in gg {
				keys << k.str()
				vals << v.str()
			}
		}
	}
	assert keys == ['a', 'b']
	assert vals[0] == "StructType{
    val: 'string from StructType'
}"
	assert vals[1] == "{'c': 10}"
}

fn test_comptime_with_dump() {
	data := Data{
		users: {
			'a': StructType{}
		}
		extra: {
			'b': {
				'c': 10
			}
		}
	}

	$for field in Data.fields {
		$if field.typ is $map {
			for k, v in data.$(field.name) {
				dump(k)
				dump(v)
			}
		}
	}
	assert true
}

fn test_comptime_dump_for_key_and_value() {
	data := Data{
		users: {
			'a': StructType{}
		}
		extra: {
			'b': {
				'c': 10
			}
		}
	}

	mut key_types := []string{}
	mut val_types := []string{}

	$for field in Data.fields {
		$if field.typ is $map {
			for k, v in data.$(field.name) {
				key_types << typeof(k).name
				val_types << typeof(v).name
			}
		}
	}
	assert val_types[0] == 'StructType'
	assert val_types[1] == 'map[string]int'

	assert key_types[0] == 'string'
	assert key_types[1] == 'string'
}

fn test_comptime_key_value_var() {
	data := Data{
		users: {
			'a': StructType{}
		}
		extra: {
			'b': {
				'c': 10
			}
		}
	}

	mut keys := []string{}
	mut vals := []string{}

	$for field in Data.fields {
		$if field.typ is $map {
			for k, v in data.$(field.name) {
				if k == 'a' {
					keys << dump(k)
					vals << dump(v.str())
				}
				if k == 'b' {
					keys << dump(k)
					vals << dump(v.str())
				}
			}
		}
	}
	assert keys[0] == 'a'
	assert keys[1] == 'b'

	assert vals[0] == "StructType{
    val: 'string from StructType'
}"
	assert vals[1] == "{'c': 10}"
}

fn test_comptime_generic_argument() {
	data := Data{
		users: {
			'a': StructType{}
		}
		extra: {
			'b': {
				'c': 10
			}
		}
	}

	$for field in Data.fields {
		$if field.typ is $map {
			for k, v in data.$(field.name) {
				process_value_from_map(v)
				assert k in ['a', 'b']
			}
		}
	}
}

fn process_value_from_map[T](v T) {
	$if T is $map {
		assert typeof(v).name == 'map[string]int'
		assert v.str() == "{'c': 10}"
		assert true
		return
	} $else $if T is $struct {
		assert typeof(v).name == 'StructType'
		assert v.str() == "StructType{
    val: 'string from StructType'
}"
		assert true
		return
	}
	assert false
}

fn encode_map[K, V](m map[K]V) string {
	return typeof(m).name
}

fn encode_array[T](arr []T) string {
	for element in arr {
		$if T is $map {
			return encode_map(element)
		}
	}
	return ''
}

fn test_comptime_infers_map_type_from_array_element() {
	x := [{
		'123': '456'
	}, {
		'abc': 'def'
	}]
	assert encode_array(x) == 'map[string]string'
}

struct Maps {
	a map[string]int
	b map[string]bool
	c map[string]f64
}

fn describe_map_field_types[T](t T) []string {
	mut decoded := []string{}
	$for f in T.fields {
		$if f is $map {
			k, v := map_key_value(t.$(f.name))
			decoded << '${typeof(k).name} ${typeof(v).name}'
		}
	}
	return decoded
}

fn map_key_value[K, V](m map[K]V) (K, V) {
	return K{}, V{}
}

fn test_comptime_reflects_map_key_and_value_types() {
	assert describe_map_field_types(Maps{}) == ['string int', 'string bool', 'string f64']
}

struct User {
pub mut:
	numbers map[string]string
}

fn test_comptime_decodes_generic_map_field() {
	res := {
		'numbers': option_inputs.Value({
			'home': option_inputs.Value('123456')
			'work': option_inputs.Value('987653')
		})
	}

	mut numbers := map[string]string{}
	decode_map(mut numbers, res['numbers']! as map[string]option_inputs.Value)!
	assert numbers == {
		'home': '123456'
		'work': '987653'
	}

	assert decode_struct[User](res)! == User{
		numbers: {
			'home': '123456'
			'work': '987653'
		}
	}
}

fn decode_struct[T](res map[string]option_inputs.Value) !T {
	mut typ := T{}
	$for field in T.fields {
		$if field.is_map {
			decode_map(mut typ.$(field.name), res[field.name]! as map[string]option_inputs.Value)!
		} $else {
			return error("The type of `${field.name}` can't be decoded.")
		}
	}
	return typ
}

fn decode_map[V](mut m map[string]V, res map[string]option_inputs.Value) ! {
	$if V is $string {
		for k, v in res {
			m[k] = v as string
		}
	} $else {
		return error("The map value can't be decoded.")
	}
}

fn marshal[T](val T) string {
	return marshal_map(val)
}

fn marshal_map[T](val map[string]T) string {
	return typeof(val).name
}

fn test_comptime_infers_partial_map_type() {
	assert marshal({
		'a': 1
	}) == 'map[string]int'
	assert marshal({
		'a': true
	}) == 'map[string]bool'
	assert marshal({
		'a': 1.2
	}) == 'map[string]f64'
}

fn merged[K, V](a map[K]V, b map[K]V) map[K]V {
	mut o := a.clone()
	for k, v in b {
		$if V is $map {
			o[k] = merged(o[k], v)
		} $else {
			o[k] = v
		}
	}
	return o
}

fn test_comptime_merges_nested_map_arguments() {
	a := {
		'aa': {
			'11': 1
		}
	}
	b := {
		'bb': {
			'22': 2
		}
	}
	c := merged(a, b)
	assert c == {
		'aa': {
			'11': 1
		}
		'bb': {
			'22': 2
		}
	}
}
