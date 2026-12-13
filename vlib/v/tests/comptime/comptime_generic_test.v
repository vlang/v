fn test_comptime_generic() {
	a := [5]int{}
	func1(&a)
}

@[inline]
pub fn func1[T](t &T) {
	func2[T](t)
}

@[inline]
pub fn func2[T](t &T) {
	$if T is $array {
		unsafe {
			for i in 0 .. t.len {
				func2(&t[i])
			}
		}
	} $else $if T is $map {
		// fake_map(t, df)
	} $else $if T is $struct {
		$for f in T.fields {
			$if f.typ is string {
			}
			// Dummy expression to generate and specify t.$(f.name)'s type

			// mut attrs := get_attrs(t.$(f.name), f)

			// if !attrs.skip() {
			// 	fake_data_wdf(&(t.$(f.name)))
			// }
		}
	} $else {
		unsafe {
			// *t = fake_primitive_value<T>(df) or { panic(err) }
		}
	}
}

struct StructType[T] {
mut:
	val T
}

type SumTypes = StructType[string] | []SumTypes | []string | bool | int | string

pub struct Count {
mut:
	total int
}

// count_chars count json sizen without new encode
pub fn (mut count Count) count_chars[T](val T) {
	$if T is $sumtype {
		$for v in val.variants {
			if val is v {
				// dump(typeof(val).name)
				count.count_chars(val)
			}
		}
	} $else $if T is $struct {
		count.chars_in_struct(val)
	} $else {
	}
}

// chars_in_struct
fn (mut count Count) chars_in_struct[T](val T) {
	$for field in T.fields {
		va := val.$(field.name)
		count.count_chars(va)
		count.count_chars(val.$(field.name))
		assert true
	}
	assert true
}

fn test_comptime_generic_recursive_argument() {
	mut count := Count{}
	count.count_chars(StructType[SumTypes]{ val: '' })
	assert true
}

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

fn (mut decoder Decoder) decode_value[T](mut val T) ! {
	$if T is $array {
		mut array_element := create_array_element(val)

		decoder.decode_value(mut array_element)!

		val << array_element
	} $else $if T is $map {
		mut map_value := create_map_value(val)

		decoder.decode_value(mut map_value)!

		val['key'] = map_value
	}
}

fn create_array_element[T](array []T) T {
	return T{}
}

fn create_map_value[K, V](map_ map[K]V) V {
	return V{}
}

fn test_comptime_generic_container_types() {
	assert decode[[]int]('[1, 2, 3]')! == [0]
	assert decode[[]string]('["1", "2", "3"]')! == ['']
	assert decode[map[string]string]('{"val": "2"}')! == {
		'key': ''
	}
	assert decode[map[string]int]('{"a": 1}')! == {
		'key': 0
	}
}

fn validate[T](values map[string]T, rules map[string][]string) ! {
	for key, _ in rules {
		value := values[key]!
		assert typeof(value).name == T.name
	}
}

fn test_comptime_generic_map_value_type() {
	validate({
		'age': 31
	}, {
		'age': [
			'required',
		]
	}) or { assert false }

	validate({
		'foo': 'bar'
	}, {
		'foo': [
			'required',
		]
	}) or { assert false }
	assert true
}

struct Parent {
pub mut:
	id    int
	name  string
	child Child
	other Other
}

struct Child {
pub mut:
	id  int
	age int
}

struct Other {
pub mut:
	id   int
	name string
}

interface IdInterface {
mut:
	id int
}

fn insert_ids[T](val T) !T {
	mut clone := val

	$for field in T.fields {
		$if field.typ is $struct {
			clone.$(field.name) = insert_ids(val.$(field.name))!
		}
	}
	$if T is IdInterface {
		clone.id = 1
	} $else {
		return error('${T.name} does not have an id field!')
	}
	return clone
}

fn test_comptime_generic_result_type() {
	inserted := insert_ids(Parent{
		name: 'test'
	})!
	assert inserted.child.id == 1
	assert inserted.other.id == 1
}

struct Struct {
	a int
}

type StructAlias = Struct

fn test_comptime_generic_unaliased_type() {
	mut a := StructAlias(Struct{})
	assert alias_first(a) == 'alias'
	assert struct_first(a) == 'struct'
}

fn alias_first[T](val T) string {
	$if T is $alias {
		return 'alias'
	} $else $if T is $struct {
		return 'struct'
	} $else {
		return 'else'
	}
}

fn struct_first[T](val T) string {
	$if T is $struct {
		return 'struct'
	} $else $if T is $alias {
		$if T.unaliased_typ is $struct {
			return 'struct'
		} $else {
			return 'alias'
		}
	} $else {
		return 'else'
	}
}
