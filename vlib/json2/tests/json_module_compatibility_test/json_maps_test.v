// vtest vflags: -w
import json2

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
