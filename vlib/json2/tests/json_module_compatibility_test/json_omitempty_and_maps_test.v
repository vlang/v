// vtest vflags: -w
import json2

pub struct MyStruct {
pub mut:
	code    int
	message string
	data    string  @[omitempty]
	data2   ?string @[omitempty]
}

fn test_simple() {
	obj := MyStruct{
		code:    1
		message: 'yes'
		data2:   'a'
	}
	assert dump(json2.encode(obj, escape_unicode: true)) == '{"code":1,"message":"yes","data2":"a"}'
}

fn test_none() {
	obj := MyStruct{
		code: 1
	}
	assert dump(json2.encode(obj, escape_unicode: true)) == '{"code":1,"message":""}'
}

struct OmitEmptyStruct {
	bug Struct @[omitempty]
}

type MyAlias = string

struct OmitEmptyAlias {
	bug MyAlias @[omitempty]
}

struct Struct {
	name string
}

struct OmitEmptyMap {
	bug map[string]string @[omitempty]
}

struct OmitEmptyArray {
	bug []string @[omitempty]
}

type MySum = int | string

struct OmitEmptySumType {
	bug MySum @[omitempty]
}

struct FNumStruct {
	f_num f64
}

struct OmitEmptyFNumStruct {
	bug FNumStruct @[omitempty]
}

fn test_struct() {
	test := OmitEmptyStruct{
		bug: Struct{}
	}
	encoded := json2.encode(test, escape_unicode: true)
	dump(encoded)
	test2 := OmitEmptyStruct{
		bug: Struct{
			name: 'mybug'
		}
	}
	encoded2 := json2.encode(test2, escape_unicode: true)
	dump(encoded2)
}

fn test_fnum_struct() {
	test := OmitEmptyFNumStruct{
		bug: FNumStruct{}
	}
	encoded := json2.encode(test, escape_unicode: true)
	dump(encoded)
	test2 := OmitEmptyFNumStruct{
		bug: FNumStruct{
			f_num: 1.5
		}
	}
	encoded2 := json2.encode(test2, escape_unicode: true)
	dump(encoded2)
}

fn test_alias() {
	test := OmitEmptyAlias{
		bug: ''
	}
	encoded := json2.encode(test, escape_unicode: true)
	dump(encoded)
	test2 := OmitEmptyAlias{
		bug: 'foo'
	}
	encoded2 := json2.encode(test2, escape_unicode: true)
	dump(encoded2)
}

fn test_map() {
	test := OmitEmptyMap{
		bug: {}
	}
	encoded := json2.encode(test, escape_unicode: true)
	dump(encoded)
	test2 := OmitEmptyMap{
		bug: {
			'foo': 'bar'
		}
	}
	encoded2 := json2.encode(test2, escape_unicode: true)
	dump(encoded2)
}

fn test_sumtype() {
	test := OmitEmptySumType{}
	encoded := json2.encode(test, escape_unicode: true)
	dump(encoded)
	test2 := OmitEmptySumType{
		bug: 1
	}
	encoded2 := json2.encode(test2, escape_unicode: true)
	dump(encoded2)
}

fn test_array() {
	test := OmitEmptyArray{
		bug: []
	}
	encoded := json2.encode(test, escape_unicode: true)
	dump(encoded)
	test2 := OmitEmptyArray{
		bug: ['1']
	}
	encoded2 := json2.encode(test2, escape_unicode: true)
	dump(encoded2)
}

pub struct User {
	name   string
	age    int
	height f64
}

type Users = map[string]User

const json_users = '{
	"tom": { "name": "Tom", "age": 45, "height": 1.97 },
	"martin": { "name": "Martin", "age": 40, "height": 1.8 }
}'

fn test_alias_with_map() {
	a := json2.decode[map[string]User{}](json_users)!
	b := json2.decode[Users](json_users)!

	assert Users(a) == b

	c := json2.encode(a, escape_unicode: true)
	d := json2.encode(b, escape_unicode: true)

	assert c == d
}

struct Test {
	optional_string       ?string
	optional_array        ?[]string
	optional_struct_array ?[]string
	optional_map          ?map[string]string
}

fn test_main() {
	test := Test{}
	encoded := json2.encode(test, escape_unicode: true)
	assert dump(encoded) == '{}'

	test2 := Test{
		optional_map: {
			'foo': 'bar'
		}
	}
	encoded2 := json2.encode(test2, escape_unicode: true)
	assert dump(encoded2) == '{"optional_map":{"foo":"bar"}}'
}
