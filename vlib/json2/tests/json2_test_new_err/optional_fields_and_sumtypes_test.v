import json2 as json

struct Test {
	optional_alias  ?MyAlias  // primitive
	optional_struct ?MyAlias2 // complex
}

struct Complex {
	a int = 3
}

type MyAlias = int
type MyAlias2 = Complex

fn test_empty() {
	test := Test{}
	encoded := json.encode(test)
	assert dump(encoded) == '{}'
	assert json.decode[Test]('{}')! == test
}

fn test_value() {
	test := Test{
		optional_alias: 1
	}
	encoded := json.encode(test)
	assert dump(encoded) == '{"optional_alias":1}'
	assert json.decode[Test]('{"optional_alias":1}')! == test
}

fn test_value_2() {
	test := Test{
		optional_alias:  1
		optional_struct: Complex{
			a: 1
		}
	}
	encoded := json.encode(test)
	assert dump(encoded) == '{"optional_alias":1,"optional_struct":{"a":1}}'
	assert json.decode[Test]('{"optional_alias":1,"optional_struct":{"a":1}}')! == test
}

struct Info {
	id    int
	items []string
	maps  map[string]string
}

fn test_decode_null_object() ! {
	info := json.decode[Info]('{"id": 22, "items": null, "maps": null}')!
	assert info.id == 22
	assert '${info.items}' == '[]'
	assert '${info.maps}' == '{}'
}

fn test_decode_missing_maps_field() ! {
	info := json.decode[Info]('{"id": 22, "items": null}')!
	assert info.id == 22
	assert '${info.items}' == '[]'
	assert '${info.maps}' == '{}'
}

type Prices = Price | []Price

pub struct ShopResponseData {
	attributes Attributes
}

struct Attributes {
	price ?Prices
}

struct Price {
	net f64
}

fn test_main() {
	data3 := json.encode(ShopResponseData{
		attributes: Attributes{
			price: Prices([Price{
				net: 1.2
			}])
		}
	})
	assert data3 == '{"attributes":{"price":[{"net":1.2,"_type":"Price"}]}}'

	entity3 := json.decode[ShopResponseData](data3) or { panic(err) }
	assert entity3 == ShopResponseData{
		attributes: Attributes{
			price: Prices([Price{
				net: 1.2
			}])
		}
	}
}

type ArrayOrString = []bool | []int | []string | string

struct Some {
	t ArrayOrString
}

fn test_json_decode_with_sumtype() {
	v1 := json.decode[Some]('{"t": ["string", "string2"]}')!
	println(v1)
	assert v1.t == ArrayOrString(['string', 'string2'])

	v2 := json.decode[Some]('{"t": [11, 22]}')!
	println(v2)
	assert v2.t == ArrayOrString([11, 22])

	v3 := json.decode[Some]('{"t": [true, false]}')!
	println(v3)
	assert v3.t == ArrayOrString([true, false])
}
